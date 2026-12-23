package skawau.app

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import com.comcast.ip4s.*
import doobie.implicits.*
import org.http4s.*
import org.http4s.ember.client.EmberClientBuilder
import org.http4s.ember.server.EmberServerBuilder
import sbirds.http.ServerTls.buildWithTls
import skawau.api.*
import sbirds.auth.{IdpDirectory, OidcClient, OidcConfig}
import skawau.auth.SecretBox
import skawau.core.Actor
import skawau.db.*
import sbirds.observe.{HttpClientTelemetry, HttpTelemetry, Metrics, RumRoutes, Telemetry}
import sbirds.http.{
  AvatarSync, Errors, Health, RateLimit, RateLimitConfig, SecurityHeaders, Spa, UserEventRoutes, UserReconciler
}
import sbirds.observe.Log
import skawau.core.ErrorCode
import sbirds.storage.S3Config
import sbirds.storage.S3BlobStore

import scala.concurrent.duration.*

final case class AppConfig(port: Int,
                           bindHost: com.comcast.ip4s.Host,
                           db: DbConfig,
                           oidc: Option[OidcConfig],
                           api: ApiConfig,
                           staticDir: Option[String],
                           s3: Option[S3Config],
                           nodeId: String,
                           publicUploadsPerMinute: Int)

object Main extends IOApp.Simple {

  // ログにトレースの ID・操作したユーザーを載せるため、IOLocal の文脈を Java のライブラリから見えるようにする
  // （IORuntime を作る前に設定する必要がある. オブジェクトの初期化は main より先に動く）
  Telemetry.prepare()

  private val version =
    Option(getClass.getPackage.getImplementationVersion).orElse(sys.env.get("APP_VERSION")).getOrElse("dev")

  private given org.typelevel.log4cats.LoggerFactory[IO] = org.typelevel.log4cats.slf4j.Slf4jFactory.create[IO]

  def run: IO[Unit] =
    for {
      cfg <- Config.load(version)
      // IP ごとの回数の制限（RATE_LIMIT_AUTH・RATE_LIMIT_PUBLIC・TRUSTED_PROXIES）
      rate <- IO.fromEither(RateLimitConfig.fromEnv().left.map(new IllegalArgumentException(_)))
      n <- Database.migrateWithRetry(cfg.db, notReady = ErrorCode.DatabaseNotReady)
      _ <- sbirds.observe.Log.println(s"[skawau] database migrated ($n migration(s) applied); node ${cfg.nodeId}")
      _ <- (for {
        _ <- Telemetry.resource("skawau", version, runtime)
        xa <- Database.transactor(cfg.db)
        _ <- gauges(xa)
        // 外への呼び出し（OIDC・Document Server・プッシュのサービス）もトレースに出す（traceparent を付けて送る）
        http <- EmberClientBuilder.default[IO].withTimeout(
          55.seconds
        ).withIdleConnectionTime(60.seconds).build.map(HttpClientTelemetry(_))
        users = new UserStore(xa)
        nodes = new NodeStore(xa)
        box = SecretBox(cfg.api.appSecret, sbirds.auth.SecretBox.previous(sys.env.get("APP_SECRET_PREVIOUS")))
        shares = new ShareStore(xa, box)
        activity = new ActivityStore(xa)
        lock = new JobLock(xa, cfg.nodeId)
        counter = new SharedCounter(xa)
        oidc <- Resource.eval(cfg.oidc.traverse(OidcClient.create(_, http)))
        blobs <- blobStore(cfg)
        // MCP の OAuth（sruru が resource を指定されて出した JWT）. リソースの URL は sruru のアプリの「MCP のリソースの URL」と同じ値
        mcpResource = cfg.api.publicUrl.stripSuffix("/") + "/mcp"
        sess = new SessionAuth(users, cfg.api, oidc.map(new sbirds.auth.McpAccessTokens(_, mcpResource)))
        files = new FileService(nodes, users, blobs, cfg.api)
        office = new OfficeService(files, http, cfg.api)
        pushStore = new sbirds.push.PushStore(xa, Some(box))
        push <- Resource.eval(sbirds.push.PushService.create(pushStore, http, cfg.api.publicUrl, "skawau"))
        notifier = new Notifier(activity, Some(push))
        topic <- Resource.eval(fs2.concurrent.Topic[IO, FeedItem])
        feed = new EventFeed(activity, topic)
        _ <- Resource.eval(startupNotes(cfg))
        // IdP（sruru）で使えなくなった利用者を止める（知らせの受け口と、1 日 1 回の照らし合わせ. OIDC を使うときだけ）
        idpEvents = new IdpUserEvents(users)
        directory = new IdpDirectory(http, cfg.oidc)
        // アイコンの sruru との連携（sruru のアプリの設定を 1 分ごとに読む. 切り替わったら登録したアイコンの表示の URL を書き換える）
        avatarSync = new AvatarSync(directory)
        loops = List[IO[Unit]](
          feed.loop,
          blobLoop(nodes, blobs),
          trashLoop(nodes, lock, cfg),
          expiryLoop(nodes, lock),
          purgeLoop(users, activity, counter, lock),
          Secrets.migrate(xa, lock, box),
          avatarSync.poll()(on => users.applyAvatarSync(on).void)
        ) :+ UserReconciler.optional(oidc, http, lock, idpEvents)(users.oidcSubs)
        _ <- loops.traverse_(_.background)
        rest =
          // ロードバランサー用のヘルスチェック。DB（プライマリ）に書けない状態なら 503
          Health.routes(
            Database.isPrimary(xa),
            s"ok ${cfg.nodeId}",
            e => Log.report(ErrorCode.HealthCheckFailed, "", e),
            errorDetail = true
          ) <+>
            UserEventRoutes.optional(oidc, idpEvents) <+>
            new AuthRoutes(oidc, users, activity, office, sess, cfg.api).routes <+>
            new UserRoutes(users, nodes, activity, files, blobs, avatarSync, sess).routes <+>
            new OfficeRoutes(office, files, nodes, shares, sess).routes <+>
            new FileRoutes(files, nodes, shares, activity, users, sess, cfg.api).routes <+>
            new TrashRoutes(nodes, sess).routes <+>
            new ShareRoutes(
              files,
              nodes,
              shares,
              activity,
              users,
              notifier,
              directory,
              sess,
              cfg.api
            ).routes <+>
            new PublicRoutes(
              files,
              nodes,
              shares,
              office,
              notifier,
              counter,
              sess,
              cfg.api,
              RateLimit.clientKey(_, rate.trustedProxies)
            ).routes <+>
            new StreamRoutes(feed, sess).routes <+>
            new DavRoutes(files, nodes, sess).routes <+>
            new OAuthRoutes(new OAuthStore(xa), nodes, activity, sess, cfg.api).routes <+>
            RumRoutes.routes <+>
            new PushRoutes(pushStore, push, sess).routes
        uploadKeys = sbirds.mcp.McpUploads.Keys.of(box.encrypt, box.decrypt)
        mcpOAuth = cfg.oidc.map(o =>
          sbirds.mcp.McpServer.OAuthResource(mcpResource, o.issuer, List("skawau:read", "skawau:write"))
        )
        // MCP のツールは REST API を内部で呼ぶ
        all = rateLimited(
          rest <+> new McpRoutes(rest, sess, cfg.api.publicUrl, uploadKeys, cfg.api.maxUploadBytes, mcpOAuth).routes,
          rate,
          cfg.publicUploadsPerMinute
        )
        // 画面（index.html）の CSP。スクリプトは同じオリジン・index.html に直接書いたもの・Document Server（api.js）・RUM だけ
        pageCsp <- Resource.eval(cfg.staticDir.flatTraverse(d =>
          Spa.indexHtml(d).attempt.map(_.toOption.map(spaCsp(_, cfg.api.office)))
        ))
        // ビルド済みの画面の配信。存在しないパスは index.html（SPA）
        app = SecurityHeaders(headerPolicy)(cfg.staticDir.fold(all)(d =>
          all <+> Spa.routes(
            d,
            r =>
              Spa.startsWith("api", "auth", "dav", "onlyoffice", "oauth", "mcp", "healthz")(r) ||
                Spa.firstSegment("d")(r),
            finish = (_, r) =>
              pageCsp.filter(_ => r.contentType.exists(_.mediaType == MediaType.text.html)).fold(r)(c =>
                r.putHeaders("Content-Security-Policy" -> c)
              ),
            appNames = sess.appNames
          )
        ))
        // バックエンドの要求をトレース・メトリクス・アクセスログにする（画面のファイル・/healthz は除く）。
        // ログの IP は回数の制限と同じ決め方（TRUSTED_PROXIES から来た要求だけ X-Forwarded-For を信じる）
        httpApp <- HttpTelemetry(
          Errors.handle(app.orNotFound, ErrorCode.Unexpected),
          List("/api", "/auth", "/mcp", "/oauth", "/dav", "/onlyoffice"),
          RateLimit.clientIp(_, rate.trustedProxies)
        )
        _ <- EmberServerBuilder.default[IO]
          .withHost(cfg.bindHost)
          .withPort(Port.fromInt(cfg.port).getOrElse(port"8080"))
          .withShutdownTimeout(5.seconds)
          .withIdleTimeout(5.minutes)
          .withHttpApp(httpApp)
          .buildWithTls
        _ <- Resource.eval(sbirds.observe.Log.println(s"[skawau] listening on :${cfg.port} (${cfg.api.publicUrl})"))
      } yield ()).useForever
    } yield ()

  /** ウイルスチェックの設定（CLAMAV・CLAMAV_ON_FAIL・CLAMAV_MAX_MB. CLAMAV がなければ調べない）。 */
  private val scanConfig: IO[Option[sbirds.storage.ScanConfig]] =
    IO.fromEither(sbirds.storage.ScanConfig.fromEnv(sbirds.http.Env.opt).left.map(new IllegalArgumentException(_)))

  private def blobStore(cfg: AppConfig): Resource[IO, Option[sbirds.storage.BlobStore]] = cfg.s3 match {
    case Some(c) => S3BlobStore.resource(c).evalTap(_.ensureBucket).evalMap(b =>
        scanConfig.map(scan => Some(sbirds.storage.ScanningBlobStore.wrap(b, scan)))
      )
    case None =>
      Resource.eval(sbirds.observe.Log.println("[skawau] WARNING: S3_ENDPOINT が未設定のため、ファイルを保存できません").as(None))
  }

  private def startupNotes(cfg: AppConfig): IO[Unit] =
    IO.whenA(cfg.api.defaultQuota.isEmpty)(sbirds.observe.Log.println(
      "[skawau] WARNING: DEFAULT_QUOTA_MB=0 のため、ユーザーの容量は無制限です（管理画面でユーザーごとに上限を付けられます）"
    )) *>
      IO.whenA(
        cfg.oidc.isEmpty
      )(sbirds.observe.Log.println("[skawau] WARNING: OIDC が未設定です。開発用のログイン（DEV_LOGIN）を使います。本番では使わないでください")) *>
      IO.whenA(
        cfg.api.office.isEmpty
      )(sbirds.observe.Log.println("[skawau] ONLYOFFICE は未設定です（ONLYOFFICE_URL）。Office 文書はダウンロードだけできます"))

  /** DB から定期的に読むメトリクス（skorimako のダッシュボード・アラート用）。 */
  private def gauges(xa: doobie.Transactor[IO]): Resource[IO, Unit] = {
    def q(sqlText: doobie.Fragment): IO[Long] = sqlText.query[Long].unique.transact(xa)
    List(
      Metrics.gauge("skawau.users.total", "有効なユーザーの数")(q(sql"select count(*) from app_user where not disabled")),
      Metrics.gauge(
        "skawau.users.active_24h",
        "24時間以内にログインしたユーザーの数"
      )(q(sql"select count(*) from app_user where last_login_at > now() - interval '24 hours'")),
      Metrics.gauge("skawau.files.total", "ファイルの数（ごみ箱の中を含む）")(q(sql"select count(*) from node where not is_dir")),
      Metrics.gauge("skawau.storage.used_bytes", "使用量の合計（バイト. 以前の版を含む）")(q(
        sql"select (select coalesce(sum(size), 0) from node where not is_dir) + (select coalesce(sum(size), 0) from file_version)"
      )),
      Metrics.gauge(
        "skawau.trash.items",
        "ごみ箱に入っているもの（起点）の数"
      )(q(sql"select count(*) from node where deleted_at is not null")),
      Metrics.gauge(
        "skawau.shares.links",
        "公開リンクの数（期限切れを除く）"
      )(q(sql"select count(*) from share where kind = 'link' and (expires_at is null or expires_at >= current_date)")),
      Metrics.gauge("skawau.blob_trash.pending", "S3 から消す待ちの中身の数")(q(sql"select count(*) from blob_trash"))
    ).sequence_
  }

  /** 完全に削除したファイル・古い版の S3 の中身を消す（全ノードで動かし、SKIP LOCKED で取り合う）。 */
  private def blobLoop(nodes: NodeStore, blobs: Option[sbirds.storage.BlobStore]): IO[Unit] =
    blobs.fold(IO.unit)(b =>
      Periodic.run(30.seconds, 30.seconds, ErrorCode.BlobCleanupFailed)(nodes.drainBlobTrash(b.delete))
    )

  /** 期限（TRASH_DAYS）を過ぎたごみ箱の中身を完全に削除する。 */
  private def trashLoop(nodes: NodeStore, lock: JobLock, cfg: AppConfig): IO[Unit] =
    Periodic.run(3.minutes, 1.hour, ErrorCode.TrashExpiryFailed)(lock.exclusive("trash-expiry", 50.minutes)(
      Telemetry.span("trash.expiry")(nodes.expiredTrash(cfg.api.trashDays, 500).flatMap(_.traverse_(n =>
        nodes.purge(n, Actor(None, "system"))
      )))
    ))

  /** 有効期限を過ぎたファイルをごみ箱へ移す。 */
  private def expiryLoop(nodes: NodeStore, lock: JobLock): IO[Unit] =
    Periodic.run(1.minute, 1.minute, ErrorCode.FileExpiryFailed)(lock.exclusive("file-expiry", 5.minutes)(
      Telemetry.span("file.expiry")(nodes.expiredFiles(500).flatMap(_.traverse_(nodes.expire)))
    ))

  private def purgeLoop(users: UserStore, activity: ActivityStore, counter: SharedCounter, lock: JobLock): IO[Unit] =
    Periodic.run(10.minutes, 1.hour, ErrorCode.PurgeFailed)(lock.exclusive("purge", 50.minutes)(
      Telemetry.span("purge")(
        IO.realTimeInstant.flatMap(users.purgeExpired) *> activity.purgeOld(180).void *> counter.purge.void
      )
    ))

  /**
   * IP ごとの回数の制限（1分あたり。ノードのメモリで数え、RATE_LIMIT_NODES で 1 台あたりの上限を割る。0 なら制限しない）。数え方は全サービス共通（sbirds.http.RateLimit.standard）:
   * ログイン（/auth/…）と OAuth の認可の画面（/oauth/authorize）を RATE_LIMIT_AUTH（既定 20）、
   * OAuth のトークンの発行・失効（/oauth/token・/oauth/revoke）と公開の API（/api/public/…）を RATE_LIMIT_PUBLIC（既定 120）で数える。
   * 直接ダウンロードのリンク（/d/…）も RATE_LIMIT_PUBLIC で数える。
   * 公開リンクへのアップロードは 1 ファイルにつき 1 要求（フォルダごと送ると 1 分に 120 件を超える）なので、別の枠
   * （RATE_LIMIT_PUBLIC_UPLOAD. 既定 600）で数える。
   */
  private def rateLimited(routes: HttpRoutes[IO], cfg: RateLimitConfig, uploadsPerMinute: Int): HttpRoutes[IO] =
    RateLimit.standard(routes, cfg, ErrorCode.TooManyRequests)(b => {
      val uploads = b.counter(uploadsPerMinute)
      {
        case RateLimit.Path("api" :: "public" :: _ :: "upload" :: Nil) => uploads
        // 直接ダウンロードのリンク（/d/{token}）は公開の API と同じ枠
        case RateLimit.Path("d" :: _ :: Nil) => b.public
      }
    })

  private val BaseCsp = "frame-ancestors 'self'; base-uri 'self'; object-src 'none'"

  /**
   * すべての応答に付けるセキュリティのヘッダー（個別に付けたものはそのまま）。
   * 画面を他のサイトの iframe に埋め込ませない（クリックジャッキング）。PDF のプレビューは同じオリジンの iframe なので SAMEORIGIN。
   */
  private val headerPolicy = SecurityHeaders.Policy(
    frameOptions = Some("SAMEORIGIN"),
    referrer = Some("same-origin"),
    csp = Some(BaseCsp)
  )

  /**
   * 画面（index.html）の CSP。スクリプトは同じオリジン・index.html に直接書いたもの（ハッシュ）・Document Server（api.js）・RUM だけ
   * （利用者が上げたファイルは text/plain で返すが、画面に差し込みが見つかったときに、上げたファイルを部品にさせないため）。
   */
  private[app] def spaCsp(indexHtml: String,
                          office: Option[OfficeConfig],
                          rum: Option[String] = RumRoutes.origin): String =
    Spa.scriptOnlyCsp(indexHtml, BaseCsp, office.flatMap(o => Spa.origin(o.url)).toList, rum)
}

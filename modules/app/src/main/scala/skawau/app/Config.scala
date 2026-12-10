package skawau.app

import sbirds.http.Env.*
import sbirds.db.*
import cats.effect.*
import skawau.api.*
import sbirds.auth.OidcConfig
import sbirds.storage.S3Config

/** 設定は環境変数から読む。 */
object Config {

  /** カンマ区切りのグループ名。 */
  private def groups(name: String): Set[String] =
    opt(name).map(_.split(',').map(_.trim).filter(_.nonEmpty).toSet).getOrElse(Set.empty)

  /** ONLYOFFICE_URL を設定したときだけ有効。JWT の秘密は Document Server の JWT_SECRET と同じ値。 */
  private def office(pub: String): Either[String, Option[OfficeConfig]] =
    opt("ONLYOFFICE_URL") match {
      case None => Right(None)
      case Some(url) =>
        opt("ONLYOFFICE_JWT_SECRET") match {
          case None => Left("ONLYOFFICE_URL を設定したときは ONLYOFFICE_JWT_SECRET（Document Server の JWT_SECRET と同じ値）も設定してください")
          case Some(sec) if sec.length < 32 => Left("ONLYOFFICE_JWT_SECRET は32文字以上にしてください（推測されると保存の知らせを偽造されます）")
          case Some(sec) =>
            Right(Some(OfficeConfig(
              url.stripSuffix("/"),
              opt("ONLYOFFICE_INTERNAL_URL").getOrElse(url).stripSuffix("/"),
              opt("ONLYOFFICE_APP_URL").getOrElse(pub).stripSuffix("/"),
              sec
            )))
        }
    }

  /** OAUTH_CLIENTS: [{"id":"skea","secret":"…","redirectUri":"https://…/callback","name":"skea","scopes":["read"]}]（scopes は省略すると read だけ） */
  private val oauthItemError =
    "OAUTH_CLIENTS の各要素には id・secret（16文字以上）・redirectUri（https://）を指定してください（scopes は read・write）"

  /** 容量の既定の上限（MB. DEFAULT_QUOTA_MB. 0 なら無制限）。 */
  private val DefaultQuotaMb = 51200L

  /** version はアプリの版（/api/client-config で返す）。 */
  def load(version: String): IO[AppConfig] = IO.fromEither(
    (for {
      dbUrl <- required("DATABASE_URL")
      dbUser <- required("DATABASE_USER")
      dbPass <- required("DATABASE_PASSWORD")
      pub <- required("PUBLIC_URL").map(_.stripSuffix("/"))
      // 開発用のログインは名前だけでだれにでも（管理者にも）なれるので、手元（localhost）かプレビューで開くときだけ（sbirds.http.Env.devLogin）
      devLogin <- devLogin(pub)
      // 待ち受けるアドレス（BIND_HOST. 既定 0.0.0.0. 開発用のログインのときは 127.0.0.1）
      bind <- bindHost(devLogin)
      oidc <- (opt("OIDC_ISSUER"), opt("OIDC_CLIENT_ID"), opt("OIDC_CLIENT_SECRET")) match {
        case (Some(i), Some(c), Some(s)) =>
          Right(Some(OidcConfig(i, c, s, s"$pub/auth/callback", opt("OIDC_GROUPS_CLAIM").getOrElse("groups"))))
        case (None, None, None) if devLogin => Right(None)
        case _ => Left("OIDC_ISSUER・OIDC_CLIENT_ID・OIDC_CLIENT_SECRET を設定してください（開発中は DEV_LOGIN=true で省略できます）")
      }
      secret <- opt("APP_SECRET") match {
        case Some(s) if s.length >= 16 => Right(s)
        case Some(_) => Left("APP_SECRET は16文字以上にしてください")
        // 固定の値は、開発用のログインで OIDC も https もないときだけ（本番の設定の誤りで使われないように）
        case None if devLogin && oidc.isEmpty && !pub.startsWith("https://") => Right("skawau-development-secret")
        case None => Left("APP_SECRET（16文字以上の秘密の値）を設定してください")
      }
      off <- office(pub)
      maxUpload = long("MAX_UPLOAD_MB").getOrElse(10240L) * 1024 * 1024
      clients <-
        OAuthClient.fromEnv(OAuthClient.Rules(itemError = oauthItemError, scopeError = Some(_ => oauthItemError)))
    } yield AppConfig(
      port = int("HTTP_PORT").getOrElse(8080),
      bindHost = bind,
      db = DbConfig(dbUrl, dbUser, dbPass, int("DATABASE_POOL_SIZE").getOrElse(10)),
      oidc = oidc,
      api = ApiConfig(
        adminGroups = groups("ADMIN_GROUPS"),
        guestGroups = groups("GUEST_GROUPS"),
        cookieSecure = pub.startsWith("https://"),
        publicUrl = pub,
        appSecret = secret,
        devLogin = devLogin,
        maxUploadBytes = maxUpload,
        // 公開リンク（ログインしない人）からの 1 ファイルの上限（既定 1024MB. MAX_UPLOAD_MB を超えない）
        publicUploadMaxBytes = math.min(maxUpload, long("PUBLIC_UPLOAD_MAX_MB").getOrElse(1024L) * 1024 * 1024),
        maxConcurrentUploads = int("MAX_CONCURRENT_UPLOADS").filter(_ > 0).getOrElse(64),
        // 未設定なら 50GB。0 で無制限（起動時に警告を出す）
        defaultQuota = Some(long("DEFAULT_QUOTA_MB").getOrElse(DefaultQuotaMb)).filter(_ > 0).map(_ * 1024 * 1024),
        versionsKept = int("VERSIONS_KEPT").getOrElse(30),
        trashDays = int("TRASH_DAYS").getOrElse(30),
        version = version,
        office = off,
        oauthClients = clients
      ),
      staticDir = opt("STATIC_DIR"),
      s3 = opt("S3_ENDPOINT").map(ep =>
        S3Config(
          ep,
          opt("S3_REGION").getOrElse("us-east-1"),
          opt("S3_BUCKET").getOrElse("skawau"),
          opt("S3_ACCESS_KEY").getOrElse(""),
          opt("S3_SECRET_KEY").getOrElse(""),
          !opt("S3_PATH_STYLE").contains("false")
        )
      ),
      nodeId = opt("NODE_ID").getOrElse(java.net.InetAddress.getLocalHost.getHostName + "-" +
        java.util.UUID.randomUUID().toString.take(8)),
      publicUploadsPerMinute = int("RATE_LIMIT_PUBLIC_UPLOAD").getOrElse(600)
    )).left.map(new IllegalArgumentException(_))
  )
}

package skawau.api

import cats.effect.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import sbirds.storage.BlobStore
import sbirds.auth.Crypto
import sbirds.db.IdpRevokeSql
import sbirds.http.AvatarSync
import sbirds.shared.{AppError, ImageType, LibErrorCode}
import skawau.auth.ApiKeys
import skawau.core.*
import skawau.db.*
import skawau.shared.*

import java.time.Instant
import java.util.UUID

/** 自分の情報・APIキー・通知、管理画面（ユーザー・監査ログ・統計）。 */
final class UserRoutes(users: UserStore,
                       nodes: NodeStore,
                       activity: ActivityStore,
                       files: FileService,
                       blobs: Option[BlobStore],
                       avatarSync: AvatarSync,
                       val sessions: SessionAuth) extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "me" => getMe(req)
    case req @ PATCH -> Root / "api" / "me" => patchMe(req)
    case req @ PUT -> Root / "api" / "me" / "avatar" => putMeAvatar(req)
    case req @ DELETE -> Root / "api" / "me" / "avatar" => deleteMeAvatar(req)
    case req @ GET -> Root / "api" / "users" / UuidVar(id) / "avatar" => getUserAvatar(req, id)
    case req @ GET -> Root / "api" / "me" / "api-keys" => getMeApiKeys(req)
    case req @ POST -> Root / "api" / "me" / "api-keys" => postMeApiKeys(req)
    case req @ DELETE -> Root / "api" / "me" / "api-keys" / UuidVar(id) => deleteMeApiKey(req, id)
    case req @ GET -> Root / "api" / "notifications" => getNotifications(req)
    case req @ GET -> Root / "api" / "notifications" / "unread" => getNotificationsUnread(req)
    case req @ POST -> Root / "api" / "notifications" / "read" => postNotificationsRead(req)
    case req @ GET -> Root / "api" / "admin" / "users" => getAdminUsers(req)
    case req @ PATCH -> Root / "api" / "admin" / "users" / UuidVar(id) => patchAdminUser(req, id)
    case req @ GET -> Root / "api" / "admin" / "audit" => getAdminAudit(req)
    case req @ GET -> Root / "api" / "admin" / "stats" => getAdminStats(req)
  }

  private def getMe(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s => me(s).flatMap(m => sessions.appNames(req).flatMap(n => Ok(m.copy(appNames = n)))))

  private def patchMe(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      body[UpdateMeReq](req)(r =>
        if r.name.exists(_.trim.length > MaxName) then err(ErrorCode.TextTooLong, s"名前は $MaxName 文字までです")
        else users.updateMe(s.userId, r.name) *> NoContent()
      )
    )

  private def putMeAvatar(req: Request[IO]): IO[Response[IO]] =
    sessionOnly(req) { s =>
      val ct = req.contentType.map(c => s"${c.mediaType.mainType}/${c.mediaType.subType}").getOrElse("")
      if synced(s) then
        if !ImageType.Raster(ct) then err(ErrorCode.AvatarFormatUnsupported) else uploadToIdp(s, req.body)
      else
        blobs match {
          case None => err(ErrorCode.AvatarStorageNotConfigured)
          case Some(_) if !ImageType.Raster(ct) => err(ErrorCode.AvatarFormatUnsupported)
          case Some(store) => storeAvatar(s, store, req.body)
        }
    }

  private def deleteMeAvatar(req: Request[IO]): IO[Response[IO]] =
    sessionOnly(req)(s =>
      if synced(s) then
        avatarSync.remove(s.user.sub).flatMap {
          case Left(e) => err(LibErrorCode.AvatarSyncUploadFailed, e)
          case Right(_) => IO.realTimeInstant.flatMap(users.bustIdpAvatar(s.userId, _)) *> NoContent()
        }
      else replaceAvatar(s.userId, None) *> NoContent()
    )

  private def getUserAvatar(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(_ =>
      users.avatarKey(id).map(k => (k, blobs)).flatMap {
        case (Some(key), Some(store)) => store.get(key).flatMap {
            case None => err(ErrorCode.AvatarNotFound)
            case Some((meta, bytes)) =>
              IO.pure(UserRoutes.avatarResponse(meta.contentType, bytes, meta.size))
          }
        case _ => err(ErrorCode.AvatarNotSet)
      }
    )

  private def getMeApiKeys(req: Request[IO]): IO[Response[IO]] =
    sessionOnly(req)(s => users.keys(s.userId).flatMap(Ok(_)))

  private def postMeApiKeys(req: Request[IO]): IO[Response[IO]] =
    sessionOnly(req)(s =>
      body[CreateApiKeyReq](req) { r =>
        val scopes = r.scopes.map(_.trim.toLowerCase).distinct
        if r.name.trim.isEmpty then err(ErrorCode.NameRequired)
        else if r.name.trim.length > MaxName then err(ErrorCode.TextTooLong, s"名前は $MaxName 文字までです")
        else if scopes.isEmpty || !scopes.forall(ApiScope.all.contains) then
          err(ErrorCode.ApiKeyScopeInvalid)
        else if scopes.contains(ApiScope.Admin) && !s.isAdmin then err(ErrorCode.ApiKeyAdminScopeAdminOnly)
        else {
          val (key, prefix) = ApiKeys.generate()
          val exp = r.expiresInDays.filter(_ > 0).map(d => Instant.now().plusSeconds(d.toLong * 86400))
          users.createKey(s.userId, r.name.trim, prefix, Crypto.sha256(key), scopes, exp).flatMap { info =>
            activity.audit(
              Some(s.userId),
              "web",
              "api_key.create",
              Some(info.id.toString),
              Json.obj("name" -> info.name.asJson, "scopes" -> scopes.asJson)
            ) *>
              Created(CreatedApiKeyDto(key, info))
          }
        }
      }
    )

  private def deleteMeApiKey(req: Request[IO], id: UUID): IO[Response[IO]] =
    sessionOnly(req)(s =>
      users.revokeKey(s.userId, id).ifM(
        activity.audit(Some(s.userId), "web", "api_key.revoke", Some(id.toString), Json.obj()) *> NoContent(),
        err(ErrorCode.ApiKeyNotFound)
      )
    )

  private def getNotifications(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      activity.notifications(s.userId, boolParam(req, "unread"), intParam(req, "limit", 100, 500)).flatMap(Ok(_))
    )

  private def getNotificationsUnread(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s => activity.unread(s.userId).flatMap(n => Ok(UnreadDto(n))))

  private def postNotificationsRead(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s => body[IdsReq](req)(r => activity.markRead(s.userId, r.ids) *> NoContent()))

  private def getAdminUsers(req: Request[IO]): IO[Response[IO]] =
    admin(req)(_ => users.list(param(req, "q")).flatMap(Ok(_)))

  private def patchAdminUser(req: Request[IO], id: UUID): IO[Response[IO]] =
    admin(req)(s =>
      body[UpdateUserReq](req) { r =>
        if id == s.userId && (r.isAdmin.contains(false) || r.disabled.contains(true)) then
          err(ErrorCode.CannotRemoveOwnAdmin)
        else {
          val quota = r.quotaMb.map(mb => Option.when(mb >= 0)(mb * 1024 * 1024))
          users.update(id, r.isAdmin, r.disabled, quota).ifM(
            activity.audit(Some(s.userId), s.viaString, "user.update", Some(id.toString), r.asJson) *> NoContent(),
            err(ErrorCode.UserNotFound)
          )
        }
      }
    )

  private def getAdminAudit(req: Request[IO]): IO[Response[IO]] =
    admin(req)(_ => activity.auditList(intParam(req, "limit", 200, 1000)).flatMap(Ok(_)))

  private def getAdminStats(req: Request[IO]): IO[Response[IO]] =
    admin(req)(_ => nodes.stats.flatMap(Ok(_)))

  private val avatarMaxBytes = 2L * 1024 * 1024

  /** アイコンを差し替える（URL は画像を変えるたびに変え、ブラウザのキャッシュを効かせる）。 */
  private def replaceAvatar(uid: UUID, key: Option[String]): IO[Unit] =
    users.setAvatar(uid, key, key.map(_ => s"/api/users/$uid/avatar?v=${Crypto.randomToken(6)}")).void

  /** 本文（画像）を一時ファイルに受け取って S3 に置く（種類は送られた Content-Type ではなく、先頭のバイトで決める）。 */
  private def storeAvatar(s: AuthSession, store: BlobStore, body: fs2.Stream[IO, Byte]): IO[Response[IO]] =
    receiveAvatar(body) { (tmp, detected) =>
      val key = s"avatars/${s.userId}/${UUID.randomUUID()}"
      (store.put(key, tmp, detected) *> replaceAvatar(s.userId, Some(key)) *> users.find(s.userId)).map(Right(_))
    }

  /**
   * アイコンを sruru と連携するか. 開発用のログインの人は sruru にいないので、連携中でも今までどおりここに保存する
   * （開発用のログインは OIDC を使わないときだけで、そのときは連携しないため、実際には起きない）。
   */
  private def synced(s: AuthSession): Boolean =
    avatarSync.enabled && !s.user.sub.startsWith(IdpRevokeSql.DevPrefix)

  /** 連携中のアイコンの登録: 画像は sruru に送り、ここには保存しない（保存してあるアイコンもそのまま）。表示は IdP のアイコンの版を付け直す。 */
  private def uploadToIdp(s: AuthSession, body: fs2.Stream[IO, Byte]): IO[Response[IO]] =
    receiveAvatar(body)((tmp, detected) =>
      fs2.io.file.Files[IO].readAll(tmp).compile.to(Array).flatMap(bytes =>
        avatarSync.upload(s.user.sub, bytes, detected).flatMap {
          case Left(e) => IO.pure(Left(AppError(LibErrorCode.AvatarSyncUploadFailed, e)))
          case Right(_) =>
            (IO.realTimeInstant.flatMap(users.bustIdpAvatar(s.userId, _)) *> users.find(s.userId)).map(Right(_))
        }
      )
    )

  /** 本文（画像）を一時ファイルに受け取り、大きさ・種類（先頭のバイトで決める）を確かめて f に渡す。応答は表示の URL。 */
  private def receiveAvatar(body: fs2.Stream[IO, Byte])(
    f: (fs2.io.file.Path, String) => IO[Either[AppError, Option[User]]]): IO[Response[IO]] =
    respond(TempUpload.receiveOr(body, avatarMaxBytes)(
      AppError(ErrorCode.AvatarTooLarge, s"画像が大きすぎます（上限 ${Bytes.format(avatarMaxBytes)}）")
    )((tmp, size) =>
      if size == 0 then IO.pure(Left(AppError(ErrorCode.AvatarEmpty)))
      else
        TempUpload.imageType(tmp).flatMap {
          case None => IO.pure(Left(AppError(ErrorCode.AvatarFormatUnsupported)))
          case Some(detected) => f(tmp, detected)
        }
    ))(u => Ok(Json.obj("avatarUrl" -> u.flatMap(_.avatarUrl).asJson)))

  /** 表示名・APIキーの名前の長さの上限。 */
  private val MaxName = 100

  private def me(s: AuthSession): IO[MeDto] =
    files.quota(s.user).map(q =>
      MeDto(
        s.user.id,
        s.user.name,
        s.user.email,
        s.user.avatarUrl,
        s.isAdmin,
        s.viaString,
        s.scopeStrings,
        q,
        isGuest = s.isGuest,
        avatarSynced = avatarSync.enabled
      )
    )

}

object UserRoutes {

  /** アイコンの応答（nosniff・1 日のキャッシュ. CSP は付けない）。 */
  def avatarResponse(contentType: String, bytes: fs2.Stream[IO, Byte], size: Long): Response[IO] =
    sbirds.http.HttpParts.imageStream(contentType, bytes, size)
}

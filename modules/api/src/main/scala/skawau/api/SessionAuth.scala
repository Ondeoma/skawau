package skawau.api

import cats.effect.*
import org.http4s.*
import org.http4s.headers.Authorization
import sbirds.auth.{Crypto, McpAccessTokens, McpGrant}
import sbirds.http.{Csrf, SessionAuthBase, SessionCookie}
import skawau.auth.ApiKeys
import skawau.core.*
import skawau.db.*

import java.nio.charset.StandardCharsets
import java.time.Instant
import java.util.UUID

/**
 * 認証: Cookie のセッション、`Authorization: Bearer <APIキー>`、WebDAV は Basic（パスワードに APIキー）。
 * mcp を渡すと、sruru が MCP 用に出したアクセストークン（JWT）も受け付ける（Claude Code などが OAuth で MCP〈とツールが呼ぶ REST〉を使う。WebDAV には使えない）。
 */
final class SessionAuth(users: UserStore, cfg: ApiConfig, mcp: Option[McpAccessTokens] = None)
  extends SessionAuthBase[AuthSession](
    new SessionCookie(cfg.cookieName, cfg.cookieSecure, cfg.sessionTtl),
    ApiKeys.looksLike
  ) {

  private def session(u: User, gs: List[Group], via: AuthVia = AuthVia.Session): AuthSession = {
    val admin = u.isAdmin || gs.exists(g => cfg.adminGroups.contains(g.name))
    AuthSession(u, gs, admin, via, isGuest = !admin && gs.exists(g => cfg.guestGroups.contains(g.name)))
  }

  private def byKey(hash: Array[Byte], dav: Boolean, mcp: Boolean = false): IO[Option[AuthSession]] =
    users.findKey(hash, Instant.now()).map(_.collect {
      // 外部のサービスとの連携で発行したキー（OAuth）は WebDAV には使えない
      case (u, gs, kid, scopes, oauth) if !(dav && oauth) =>
        session(u, gs, AuthVia.ApiKey(kid, scopes.flatMap(Scope.parse).toSet, dav, mcp))
    })

  override protected def mcpTokens: Option[McpAccessTokens] = mcp

  /**
   * MCP のアクセストークンの持ち主: sub の利用者（一度 skawau にログインした人. 無効・IdP で停止中は除く）。
   * APIキーと同じ扱い（MCP 経由・スコープは read〈:write があれば write も. admin は付けない〉・WebDAV ではない）。
   * キーの ID はクライアントごとに決まった値（クライアントの ID から作る）。
   */
  override protected def findOAuth(g: McpGrant, req: Request[IO]): IO[Option[AuthSession]] =
    users.usableBySub(g.sub).map(_.map { (u, gs) =>
      val scopes = Set(Scope.Read) ++ Option.when(g.canWrite)(Scope.Write)
      val kid = UUID.nameUUIDFromBytes(("oauth:" + g.clientId).getBytes(StandardCharsets.UTF_8))
      session(u, gs, AuthVia.ApiKey(kid, scopes, dav = false, mcp = true))
    })

  /** Bearer の APIキー. MCP のツールは REST API を内部で呼ぶ（その印のヘッダーで、変更履歴の経路を mcp にする）. */
  protected def findKey(hash: Array[Byte], req: Request[IO], now: Instant): IO[Option[AuthSession]] =
    byKey(hash, dav = false, mcp = SessionAuthBase.mcp(req, McpHeader))

  protected def findSession(hash: Array[Byte], now: Instant): IO[Option[AuthSession]] =
    users.findSession(hash, now).map(_.map((u, gs) => session(u, gs)))

  protected def sessionClaims(hash: Array[Byte]): IO[Option[String]] = users.sessionClaims(hash)

  protected def deleteSession(hash: Array[Byte]): IO[Unit] = users.deleteSession(hash)

  /** WebDAV: Basic（ユーザー名は何でもよく、パスワードに APIキー）または Bearer。Cookie は使わない。 */
  def fromDav(req: Request[IO]): IO[Option[AuthSession]] =
    req.headers.get[Authorization] match {
      case Some(Authorization(BasicCredentials(_, pass))) if ApiKeys.looksLike(pass) =>
        byKey(Crypto.sha256(pass), dav = true)
      case _ => bearer(req).fold(IO.pure(None))(t => byKey(Crypto.sha256(t), dav = true))
    }

  /**
   * この画面から送られた要求か（Cookie のセッションでの更新系の要求に使う CSRF の対策）。
   * SameSite=Lax の Cookie は同じサイトの別のサブドメインからの送信を防げないため、Sec-Fetch-Site と Origin（なければ Referer）で確かめる。
   */
  private val csrf = Csrf.Policy(cfg.publicUrl)

  def sameOrigin(req: Request[IO]): Boolean = Csrf.fromOwnScreen(req, csrf)

  def sessionFor(userId: UUID): IO[Option[AuthSession]] =
    users.withGroups(userId).map(_.map((u, gs) => session(u, gs)))

  /** claims: LoginResult.sessionClaims（開発用のログインでは None）. */
  def issue(user: User, claims: Option[String] = None): IO[ResponseCookie] =
    cookie.issue((hash, expires) => users.createSession(hash, user.id, expires, claims))
}

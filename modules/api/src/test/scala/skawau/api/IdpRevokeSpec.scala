package skawau.api

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import munit.CatsEffectSuite
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.client.Client
import org.http4s.dsl.io.*
import org.http4s.headers.Authorization
import org.http4s.implicits.*
import sbirds.auth.{Crypto, IdpDirectory, OidcClient, OidcConfig, UserEvent}
import sbirds.http.{UserEventRoutes, UserReconciler}
import skawau.auth.ApiKeys
import skawau.core.User
import skawau.db.UserStore

import doobie.implicits.*
import doobie.postgres.implicits.*

import java.util.UUID

/**
 * IdP（sruru）で使えなくなった利用者を止める・戻す（IdpUserEvents・/auth/user-events・照らし合わせ）と、
 * ログインしたセッションに持つ項目（ID トークンそのものは持たない）.
 * TEST_DATABASE_URL がなければ飛ばす（例: jdbc:postgresql://localhost:54340/skawau_test）.
 */
class IdpRevokeSpec extends CatsEffectSuite {

  private val cfg: Option[DbConfig] = sys.env.get("TEST_DATABASE_URL").map(url =>
    DbConfig(
      url,
      sys.env.getOrElse("TEST_DATABASE_USER", "skawau"),
      sys.env.getOrElse("TEST_DATABASE_PASSWORD", "skawau")
    )
  )

  private val xaFixture = ResourceSuiteLocalFixture(
    "xa",
    cfg.fold(Resource.eval(IO.raiseError[doobie.Transactor[IO]](new RuntimeException("no db"))))(c =>
      Resource.eval(Database.migrate(c)) *> Database.transactor(c)
    )
  )

  override def munitFixtures = if cfg.isDefined then List(xaFixture) else Nil

  private val apiCfg =
    ApiConfig(
      adminGroups = Set.empty,
      cookieSecure = false,
      publicUrl = "http://localhost",
      appSecret = "secret-0123456789abcdefghijklmnopqrs"
    )
  private val oidcCfg = OidcConfig("http://idp.invalid", "skawau", "secret", "http://localhost/auth/callback")

  private final case class Env(users: UserStore, sess: SessionAuth, events: IdpUserEvents)

  private final case class Who(user: User, cookie: String, key: String)

  private def withDb(name: String)(body: Env => IO[Unit]): Unit =
    test(name) {
      if cfg.isEmpty then IO(assume(false, "TEST_DATABASE_URL が未設定"))
      else {
        val users = new UserStore(xaFixture())
        body(Env(users, new SessionAuth(users, apiCfg), new IdpUserEvents(users)))
      }
    }

  /** ログインした人（画面のセッションと API キー）. */
  private def login(e: Env, name: String): IO[Who] =
    for {
      u <- e.users.upsert(s"test:${UUID.randomUUID()}", name, None, None)
      c <- e.sess.issue(u)
      (key, prefix) = ApiKeys.generate()
      _ <- e.users.createKey(u.id, "k", prefix, Crypto.sha256(key), List("read"), None)
    } yield Who(u, c.content, key)

  private def bySession(e: Env, w: Who): IO[Boolean] =
    e.sess.fromRequest(Request[IO]().addCookie("skawau_session", w.cookie)).map(_.isDefined)

  private def byKey(e: Env, w: Who): IO[Boolean] =
    e.sess.fromRequest(Request[IO]().putHeaders(Authorization(Credentials.Token(AuthScheme.Bearer, w.key))))
      .map(_.isDefined)

  private def byDav(e: Env, w: Who): IO[Boolean] =
    e.sess.fromDav(Request[IO]().putHeaders(Authorization(BasicCredentials("x", w.key)))).map(_.isDefined)

  private def form(token: String) =
    Request[IO](Method.POST, uri"/auth/user-events").withEntity(UrlForm("user_update_token" -> token))

  withDb("revoked でセッションが消え、API キー・WebDAV も断る。restored で戻り、管理者の disabled は残る") { e =>
    for {
      w <- login(e, "止める")
      _ <- (bySession(e, w), byKey(e, w), byDav(e, w)).tupled.map(r => assertEquals(r, (true, true, true)))
      _ <- e.events.revoked(w.user.sub, "disabled")
      _ <- (bySession(e, w), byKey(e, w), byDav(e, w)).tupled.map(r => assertEquals(r, (false, false, false)))
      _ <- e.sess.sessionFor(w.user.id).map(s => assertEquals(s, None, "Office の保存・共有の確認にも使わない"))
      // 何度呼ばれても同じ
      _ <- e.events.revoked(w.user.sub, "deleted")
      listed <- e.users.list(Some("止める")).map(_.find(_.id == w.user.id).get)
      _ = assert(listed.idpRevoked && !listed.disabled, "管理画面に IdP で停止中と出る（disabled とは別）")
      _ <- e.events.restored(w.user.sub) *> e.events.restored(w.user.sub)
      _ <- (bySession(e, w), byKey(e, w)).tupled.map(r => assertEquals(r, (false, true), "消したセッションは戻らない. キーは戻る"))
      // 管理者が無効にした人は、IdP で戻しても無効のまま
      _ <- e.users.update(w.user.id, None, Some(true), None)
      _ <- e.events.revoked(w.user.sub, "disabled") *> e.events.restored(w.user.sub)
      _ <- byKey(e, w).map(ok => assert(!ok))
      _ <- e.users.find(w.user.id).map(u => assertEquals(u.map(_.disabled), Some(true)))
      // 知らない sub は何もしない
      _ <- e.events.revoked("test:unknown-sub", "deleted") *> e.events.restored("test:unknown-sub")
    } yield ()
  }

  withDb("IdP で止めた人は、共有の相手の候補・メールでの照会に出ない（戻すと出る）") { e =>
    val oauth = new skawau.db.OAuthStore(xaFixture())
    val name = s"候補${UUID.randomUUID().toString.take(8)}"
    val mail = s"$name@example.com".toLowerCase
    def shown(u: User, in: Boolean) =
      for {
        found <- e.users.sharees(name, UUID.randomUUID())
        byEmail <- oauth.usersByEmail(List(mail))
      } yield {
        assertEquals(found.users.exists(_.id == u.id), in, "共有の相手の候補")
        assertEquals(byEmail.exists(_._1 == u.id), in, "兄弟のサービスからのメールでの照会（録画の共有先）")
      }
    for {
      u <- e.users.upsert(s"test:${UUID.randomUUID()}", name, Some(mail), None)
      _ <- shown(u, true)
      _ <- e.events.revoked(u.sub, "disabled")
      _ <- shown(u, false)
      _ <- e.events.restored(u.sub)
      _ <- shown(u, true)
    } yield ()
  }

  withDb("ログイン（upsert）で IdP で止めた印が外れる") { e =>
    for {
      w <- login(e, "戻る")
      _ <- e.events.revoked(w.user.sub, "access_removed")
      _ <- byKey(e, w).map(ok => assert(!ok))
      _ <- e.users.upsert(w.user.sub, w.user.name, None, None)
      _ <- byKey(e, w).map(ok => assert(ok))
    } yield ()
  }

  withDb("/auth/user-events: 偽の JWT は 401、本文が無ければ 400、確かめた知らせで止める・戻す") { e =>
    for {
      oidc <- OidcClient.create(oidcCfg, Client.fromHttpApp(HttpApp.notFound[IO]))
      real = UserEventRoutes(oidc, e.events).orNotFound
      _ <- real.run(form("abc.def.ghi")).map(r => assertEquals(r.status, Status.Unauthorized))
      _ <- real.run(Request[IO](Method.POST, uri"/auth/user-events").withEntity(UrlForm()))
        .map(r => assertEquals(r.status, Status.BadRequest))
      w <- login(e, "知らせ")
      stub = (ev: UserEvent) => UserEventRoutes.of(_ => IO.pure(Right(ev)), e.events).orNotFound
      _ <- stub(UserEvent.Revoked(w.user.sub, "consent_revoked")).run(form("x"))
        .map(r => assertEquals(r.status, Status.NoContent))
      _ <- byKey(e, w).map(ok => assert(!ok))
      _ <- stub(UserEvent.Updated(w.user.sub, Json.obj())).run(form("x")).map(r =>
        assertEquals(r.status, Status.NoContent)
      )
      _ <- byKey(e, w).map(ok => assert(ok))
    } yield ()
  }

  withDb("1 日 1 回の照らし合わせ: revoked の人を止め、active で戻す") { e =>
    def directory(answer: String => Json) = new IdpDirectory(
      Client.fromHttpApp(HttpRoutes.of[IO] {
        case req @ POST -> Root / "api" / "directory" / "status" =>
          req.as[Json].flatMap(j =>
            Ok(Json.obj("users" -> Json.fromValues(j.hcursor.get[List[String]]("subs").getOrElse(Nil).map(answer))))
          )
      }.orNotFound),
      Some(oidcCfg)
    )
    for {
      w <- login(e, "照合")
      _ <- e.users.oidcSubs.map(s => assert(s.contains(w.user.sub)))
      revoke = directory(s => Json.obj("sub" -> s.asJson, "status" -> "revoked".asJson, "reason" -> "deleted".asJson))
      r <- new UserReconciler(revoke, IO.pure(List(w.user.sub)), e.events).runOnce
      _ = assertEquals(r.revoked, 1)
      _ <- byKey(e, w).map(ok => assert(!ok))
      active = directory(s => Json.obj("sub" -> s.asJson, "status" -> "active".asJson))
      _ <- new UserReconciler(active, IO.pure(List(w.user.sub)), e.events).runOnce
      _ <- byKey(e, w).map(ok => assert(ok))
    } yield ()
  }

  /** 署名を確かめない読み取り用の JWT（ヘッダー・本文・偽の署名）. */
  private def jwt(claims: Json): String = {
    val b64 = (s: String) => java.util.Base64.getUrlEncoder.withoutPadding.encodeToString(s.getBytes("UTF-8"))
    b64("""{"alg":"none"}""") + "." + b64(claims.noSpaces) + ".sig"
  }

  withDb("セッションには ID トークンを持たず、要る項目だけを持つ. 前の版が持った ID トークンからもアプリの一覧を読む") { e =>
    val claims = Json.obj(
      "iss" -> "https://idp.example".asJson,
      "aud" -> "skawau".asJson,
      "sub" -> "oidc-claims".asJson,
      "email" -> "hanako@example.com".asJson,
      "nonce" -> "n".asJson,
      "sbirds_apps" -> Json.obj("stui" -> "チャット".asJson)
    )
    val xa = xaFixture()
    for {
      u <- e.users.upsert(s"test:${UUID.randomUUID()}", "項目 花子", None, None)
      res = sbirds.auth.LoginResult(sbirds.auth.Identity(u.sub, None, u.name, Nil), jwt(claims))
      c <- e.sess.issue(u, Some(res.sessionClaims)).map(_.content)
      req = Request[IO]().addCookie("skawau_session", c)
      s <- sql"select sso_claims from session where token_hash = ${Crypto.sha256(c)}".query[Option[String]].unique
        .transact(xa)
      kept = s.flatMap(io.circe.parser.parse(_).toOption).flatMap(_.asObject).map(_.keys.toSet)
      _ = assertEquals(kept, Some(Set("iss", "aud", "sub", "sbirds_apps")))
      n <- e.sess.appNames(req)
      _ = assertEquals((n.get("stui"), n.get("_sso:sub")), (Some("チャット"), Some("oidc-claims")))
      // 前の版（ID トークンそのもの）の値
      _ <- sql"update session set sso_claims = ${jwt(claims)} where token_hash = ${Crypto.sha256(c)}".update.run
        .transact(xa)
      n2 <- e.sess.appNames(req)
      _ = assertEquals(n2.get("stui"), Some("チャット"))
      // ログアウトはセッションを消す
      _ <- e.sess.revoke(req)
      _ <- e.sess.fromRequest(req).map(r => assert(r.isEmpty))
    } yield ()
  }
}

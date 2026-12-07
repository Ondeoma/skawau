package skawau.api

import cats.effect.*
import io.circe.Json
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import org.http4s.client.Client
import org.http4s.headers.Authorization
import sbirds.auth.OidcConfig

import java.net.URLEncoder
import java.nio.charset.StandardCharsets
import scala.concurrent.duration.*

/** IdP（sruru）に登録された、skawau を使える人. sub は skawau のログインのときと同じ値. */
final case class IdpUser(sub: String, name: String, email: Option[String])

/**
 * sruru の利用者を探す（`GET {issuer}/api/directory/users`. クライアントの認証は OIDC のクライアント ID・シークレットの Basic）.
 * まだログインしたことのない人へも先に共有できるようにするため. sruru 以外の IdP や、つながらないときは空（共有の候補は skawau の利用者だけになる）.
 */
final class IdpDirectory(http: Client[IO], oidc: Option[OidcConfig]) {

  private val Timeout = 3.seconds

  private def enc(s: String) = URLEncoder.encode(s, StandardCharsets.UTF_8)

  def search(q: String, limit: Int): IO[List[IdpUser]] =
    oidc.filter(_ => q.trim.nonEmpty).fold(IO.pure(List.empty[IdpUser])) { c =>
      val uri = Uri.unsafeFromString(c.issuer.stripSuffix("/") + "/api/directory/users")
        .withQueryParam("q", q.trim).withQueryParam("limit", limit)
      val req = Request[IO](Method.GET, uri)
        .putHeaders(Authorization(BasicCredentials(enc(c.clientId), enc(c.clientSecret))))
      http.run(req).use { r =>
        if r.status.isSuccess then
          r.as[Json].map(_.hcursor.downField("users").as[List[Json]].getOrElse(Nil).flatMap { j =>
            val h = j.hcursor
            for {
              sub <- h.get[String]("sub").toOption.filter(_.nonEmpty)
              name <- h.get[String]("name").toOption
            } yield IdpUser(sub, name, h.get[Option[String]]("email").toOption.flatten)
          })
        else IO.pure(Nil)
      }.timeout(Timeout).handleError(_ => Nil)
    }
}

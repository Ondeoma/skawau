package skawau.api

import cats.effect.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import sbirds.http.Sse
import skawau.core.ErrorCode

import java.util.UUID

/** 画面に知らせる出来事（ファイルの変更、ユーザーへの通知）。 */
enum FeedItem {
  case Changed(
    userId: UUID,
    eventId: Long)
  case Notified(
    userId: UUID)
}

final class StreamRoutes(feed: EventFeed, val sessions: SessionAuth) extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "stream" => getStream(req)
  }

  /** 自分に関係するファイルの変更（change）と通知（notify）。届いたら画面が表示中の一覧を取り直す。 */
  private def getStream(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      feed.subscribe(s.userId).flatMap {
        case None => err(ErrorCode.TooManyStreams)
        case Some(items) =>
          IO.pure(Sse.response("skawau.sse.connections", sessions.fromRequest(req).map(_.isDefined))(items.collect {
            case FeedItem.Changed(u, id) if u == s.userId => Sse.event("change", Json.obj("latest" -> id.asJson))
            case FeedItem.Notified(u) if u == s.userId => Sse.event("notify")
          }))
      }
    )
}

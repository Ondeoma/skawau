package skawau.api

import cats.effect.*
import cats.syntax.all.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import skawau.core.*
import skawau.db.*

import java.util.UUID

/** ごみ箱の REST API（所有者のものだけ）。 */
final class TrashRoutes(nodes: NodeStore, val sessions: SessionAuth) extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "trash" => getTrash(req)
    case req @ POST -> Root / "api" / "trash" / UuidVar(id) / "restore" => postTrashRestore(req, id)
    case req @ DELETE -> Root / "api" / "trash" / UuidVar(id) => deleteTrash(req, id)
    case req @ DELETE -> Root / "api" / "trash" => emptyTrash(req)
  }

  private def getTrash(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s => nodes.trashList(s.userId).flatMap(Ok(_)))

  private def postTrashRestore(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(s =>
      nodes.trashed(s.userId, id).flatMap {
        case None => err(ErrorCode.TrashItemNotFound)
        case Some(n) =>
          nodes.restore(n, Actor.of(s)).flatMap(r => nodes.dto(Viewer.of(s), r.id)).flatMap(d => Ok(d.get))
      }
    )

  private def deleteTrash(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(s =>
      nodes.trashed(s.userId, id).flatMap {
        case None => err(ErrorCode.TrashItemNotFound)
        case Some(n) => nodes.purge(n, Actor.of(s)) *> NoContent()
      }
    )

  private def emptyTrash(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s => nodes.trashRoots(s.userId).flatMap(_.traverse_(nodes.purge(_, Actor.of(s)))) *> NoContent())
}

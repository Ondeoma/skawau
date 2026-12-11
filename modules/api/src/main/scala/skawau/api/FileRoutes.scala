package skawau.api

import sbirds.shared.AppError
import cats.effect.*
import cats.syntax.all.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import skawau.core.*
import skawau.db.*
import skawau.shared.*

import java.util.UUID

/** ファイル・フォルダ・版・お気に入り・検索・一覧の REST API（ごみ箱は TrashRoutes、共有は ShareRoutes）。 */
final class FileRoutes(files: FileService,
                       nodes: NodeStore,
                       shares: ShareStore,
                       activity: ActivityStore,
                       users: UserStore,
                       val sessions: SessionAuth,
                       cfg: ApiConfig) extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {

    // ---------------------------------------------------------------- フォルダ

    case req @ GET -> Root / "api" / "files" / "root" => getFilesRoot(req)
    case req @ GET -> Root / "api" / "files" / "resolve" => getFilesResolve(req)
    case req @ GET -> Root / "api" / "files" / UuidVar(id) => getFile(req, id)
    case req @ GET -> Root / "api" / "files" / UuidVar(id) / "children" => getFileChildren(req, id)
    case req @ POST -> Root / "api" / "files" / UuidVar(id) / "folders" => postFileFolders(req, id)
    case req @ POST -> Root / "api" / "files" / UuidVar(id) / "new" => postFileNew(req, id)
    case req @ PUT -> Root / "api" / "files" / UuidVar(id) / "upload" => putFileUpload(req, id)
    case req @ GET -> Root / "api" / "files" / UuidVar(id) / "content" => getFileContent(req, id)
    case req @ PUT -> Root / "api" / "files" / UuidVar(id) / "content" => putFileContent(req, id)
    case req @ GET -> Root / "api" / "files" / "zip" => getFilesZip(req)
    case req @ PATCH -> Root / "api" / "files" / UuidVar(id) => patchFile(req, id)
    case req @ PUT -> Root / "api" / "files" / UuidVar(id) / "expiry" => putFileExpiry(req, id)
    case req @ POST -> Root / "api" / "files" / "transfer" => postFilesTransfer(req)
    case req @ POST -> Root / "api" / "files" / "delete" => postFilesDelete(req)
    case req @ PUT -> Root / "api" / "files" / UuidVar(id) / "favorite" => putFileFavorite(req, id)
    case req @ DELETE -> Root / "api" / "files" / UuidVar(id) / "favorite" => deleteFileFavorite(req, id)
    case req @ GET -> Root / "api" / "files" / UuidVar(id) / "versions" => getFileVersions(req, id)
    case req @ GET -> Root / "api" / "files" / UuidVar(id) / "versions" / UuidVar(vid) / "content" =>
      getFileVersionContent(req, id, vid)
    case req @ POST -> Root / "api" / "files" / UuidVar(id) / "versions" / UuidVar(vid) / "restore" =>
      postFileVersionRestore(req, id, vid)
    case req @ DELETE -> Root / "api" / "files" / UuidVar(id) / "versions" / UuidVar(vid) =>
      deleteFileVersion(req, id, vid)
    case req @ GET -> Root / "api" / "files" / UuidVar(id) / "activity" => getFileActivity(req, id)
    case req @ GET -> Root / "api" / "activity" => getActivity(req)
    case req @ GET -> Root / "api" / "recent" => getRecent(req)
    case req @ GET -> Root / "api" / "favorites" => getFavorites(req)
    case req @ GET -> Root / "api" / "search" => getSearch(req)
    case req @ GET -> Root / "api" / "shared-with-me" => getSharedWithMe(req)
    case req @ GET -> Root / "api" / "shared-by-me" => getSharedByMe(req)
  }

  private def getFilesRoot(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s => nodes.root(s.userId).flatMap(folderDto(s, _)).flatMap(Ok(_)))

  private def getFilesResolve(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      nodes.root(s.userId).flatMap(root =>
        nodes.resolve(root.id, Names.segments(param(req, "path").getOrElse("/")))
      ).flatMap {
        case None => err(ErrorCode.NodeNotFound)
        case Some(n) => dtoOf(s, n).flatMap(d => nodes.withPaths(v(s), List(n -> d))).flatMap(h => Ok(h.head))
      }
    )

  private def getFile(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(s =>
      respond(files.node(v(s), id, Access.View))((n, _) =>
        dtoOf(s, n).flatMap(d => nodes.withPaths(v(s), List(n -> d))).flatMap(h => Ok(h.head))
      )
    )

  private def getFileChildren(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(s =>
      respond(files.folder(v(s), id, Access.View))((n, _) => folderDto(s, n).flatMap(Ok(_)))
    )

  private def postFileFolders(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(s => body[NameReq](req)(r => nodeResult(s)(files.createFolder(Actor.of(s), v(s), id, r.name))))

  private def postFileNew(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(s => body[NameReq](req)(r => nodeResult(s)(files.createEmpty(Actor.of(s), v(s), id, r.name))))

  private def putFileUpload(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req) { s =>
      param(req, "name") match {
        case None => err(ErrorCode.NameParamRequired)
        case Some(name) =>
          val rel = param(req, "path").map(Names.segments).getOrElse(Nil)
          // 本文を受け取る前に権限を確かめる（書けないフォルダへ大きな本文を送りつけて、ディスクを使わせないように）
          val conflict = OnConflict.parse(param(req, "conflict"))
          respond(files.parseExpiry(param(req, "expires")))(at =>
            respond(files.folder(v(s), id, Access.Edit))((dir, _) =>
              nodeResult(s)(files.withExpiry(at)(files.receiveUpload(req, dir, rel, name, conflict)(tmp =>
                files.upload(Actor.of(s), v(s), id, rel, name, tmp, conflict)
              )))
            )
          )
      }
    }

  private def getFileContent(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(s =>
      respond(files.node(v(s), id, Access.View))((n, _) =>
        if n.isDir then Serve.zip(files, List(n), n.name, s.viaString)
        else Serve.node(req, files, n, boolParam(req, "download"), s.viaString)
      )
    )

  private def putFileContent(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(s =>
      respond(files.parseExpiry(param(req, "expires")))(at =>
        respond(files.node(v(s), id, Access.Edit))((n, _) =>
          nodeResult(s)(files.withExpiry(at)(files.receiveFor(req, n.ownerId, credit = n.size)(tmp =>
            files.writeTo(Actor.of(s), n, tmp, EventKind.Updated, param(req, "version").flatMap(_.toIntOption))
          )))
        )
      )
    )

  private def getFilesZip(req: Request[IO]): IO[Response[IO]] =
    authed(req) { s =>
      idsParam(req, "ids").traverse[IO, Either[AppError, (Node, Access)]](id =>
        files.node(v(s), id, Access.View)
      ).flatMap { rs =>
        val ok = rs.collect { case Right((n, _)) => n }
        if ok.isEmpty then err(ErrorCode.FileNotFound)
        else Serve.zip(files, ok, "skawau", s.viaString)
      }
    }

  private def patchFile(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(s => body[NameReq](req)(r => nodeResult(s)(files.rename(Actor.of(s), v(s), id, r.name))))

  private def putFileExpiry(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(s =>
      body[ExpiryReq](req)(r =>
        respond(files.parseExpiry(r.expiresAt))(at => nodeResult(s)(files.setExpiry(v(s), id, at)))
      )
    )

  private def postFilesTransfer(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      body[MoveReq](req)(r =>
        batch(s, r.ids)(id =>
          files.transfer(Actor.of(s), v(s), id, r.targetId, r.copy, OnConflict.parse(r.conflict)).map(_.map(Some(_)))
        )
      )
    )

  private def postFilesDelete(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      body[IdsReq](req)(r => batch(s, r.ids)(id => files.trash(Actor.of(s), v(s), id).map(_.as(None))))
    )

  private def putFileFavorite(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(s =>
      respond(files.node(v(s), id, Access.View))(_ => nodes.setFavorite(s.userId, id, on = true) *> NoContent())
    )

  private def deleteFileFavorite(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(s => nodes.setFavorite(s.userId, id, on = false) *> NoContent())

  private def getFileVersions(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(s =>
      respond(files.node(v(s), id, Access.View)) {
        (n, _) =>
          (nodes.versions(n.id), n.modifiedBy.flatTraverse(users.brief)).tupled.flatMap {
            (vs, mod) =>
              {
                val current = VersionDto(n.id, n.version, n.size, n.updatedAt, mod, current = true)
                Ok(current :: vs.map((r, u) => VersionDto(r.id, r.version, r.size, r.createdAt, u, current = false)))
              }
          }
      }
    )

  private def getFileVersionContent(req: Request[IO], id: UUID, vid: UUID): IO[Response[IO]] =
    authed(req)(s =>
      respond(files.node(v(s), id, Access.View))((n, _) =>
        nodes.version(n.id, vid).flatMap {
          case None => err(ErrorCode.VersionNotFound)
          case Some(r) =>
            val old = n.copy(
              blobKey = Some(r.blobKey),
              size = r.size,
              version = r.version,
              etag = s"v${r.id}",
              updatedAt = r.createdAt,
              name =
                s"${FileKind.base(n.name)} (版${r.version})${Option(FileKind.ext(n.name)).filter(_.nonEmpty).fold("")("." +
                    _)}"
            )
            Serve.node(req, files, old, download = true, s.viaString)
        }
      )
    )

  private def postFileVersionRestore(req: Request[IO], id: UUID, vid: UUID): IO[Response[IO]] =
    authed(req)(s =>
      respond(files.node(v(s), id, Access.Edit))((n, _) => nodeResult(s)(files.restoreVersion(Actor.of(s), n, vid)))
    )

  private def deleteFileVersion(req: Request[IO], id: UUID, vid: UUID): IO[Response[IO]] =
    authed(req)(s =>
      respond(files.node(v(s), id, Access.Owner))((n, _) =>
        nodes.deleteVersion(n.id, vid).ifM(NoContent(), err(ErrorCode.VersionNotFound))
      )
    )

  private def getFileActivity(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(s =>
      respond(files.node(v(s), id, Access.View))((n, _) => activity.forNode(s.userId, n, 100).flatMap(Ok(_)))
    )

  private def getActivity(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      activity.forViewer(
        v(s),
        param(req, "before").flatMap(_.toLongOption),
        intParam(req, "limit", 100, 500)
      ).flatMap(Ok(_))
    )

  private def getRecent(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s => hits(s, nodes.recent(v(s), intParam(req, "limit", 50, 200))))

  private def getFavorites(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s => hits(s, nodes.favorites(v(s))))

  private def getSearch(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      param(req, "q").fold(Ok(List.empty[NodeHitDto]))(q =>
        hits(s, nodes.search(v(s), q, intParam(req, "limit", 100, 500)))
      )
    )

  private def getSharedWithMe(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s => hits(s, nodes.sharedWithMe(v(s))))

  private def getSharedByMe(req: Request[IO]): IO[Response[IO]] =
    authed(req) { s =>
      for {
        ss <- shares.byOwner(s.userId, cfg.publicUrl)
        items <- nodes.dtosByIds(v(s), ss.map(_.nodeId))
        hs <- nodes.withPaths(v(s), items)
        byId = hs.map(h => h.node.id -> h).toMap
        res <- Ok(ss.flatMap(sh => byId.get(sh.nodeId).map(h => SharedByMeDto(sh, h.node, h.path))))
      } yield res
    }

  private def v(s: AuthSession): Viewer = Viewer.of(s)

  private def dtoOf(s: AuthSession, n: Node): IO[NodeDto] = nodes.dto(v(s), n.id).map(_.get)

  private def folderDto(s: AuthSession, n: Node): IO[FolderDto] = nodes.folder(v(s), n)

  private def nodeResult(s: AuthSession)(r: Res[Node]): IO[Response[IO]] = respond(r)(n => dtoOf(s, n).flatMap(Ok(_)))

  /** まとめて処理する（失敗しても続け、失敗した名前と理由を返す）。一度に MaxBatch 件まで。 */
  private def batch(s: AuthSession, ids: List[UUID])(f: UUID => Res[Option[Node]]): IO[Response[IO]] =
    if ids.distinct.size > MaxBatch then err(ErrorCode.TooManyItems, s"一度に $MaxBatch 件までです")
    else
      ids.distinct.traverse(id =>
        f(id).flatMap {
          case Right(n) => n.traverse(dtoOf(s, _)).map(d => Right(d))
          // 見られないものの名前は出さない
          case Left(e) => nodes.access(v(s), id).map(n => Left(s"${n.fold("?")(_._1.name)}: ${e.message}"))
        }
      ).flatMap { rs =>
        Ok(BatchResultDto(rs.collect { case Right(Some(d)) => d }, rs.collect { case Left(m) => m }))
      }

  private val MaxBatch = 1000

  private def hits(s: AuthSession, items: IO[List[(Node, NodeDto)]]): IO[Response[IO]] =
    items.flatMap(nodes.withPaths(v(s), _)).flatMap(Ok(_))
}

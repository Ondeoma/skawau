package skawau.api

import sbirds.shared.AppError
import cats.effect.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import skawau.auth.Signed
import skawau.core.*
import skawau.db.*
import sbirds.observe.{Log, Metrics}
import skawau.shared.*

import java.util.UUID

final class OfficeRoutes(office: OfficeService,
                         files: FileService,
                         nodes: NodeStore,
                         shares: ShareStore,
                         val sessions: SessionAuth)
  extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "files" / UuidVar(id) / "office" => getFileOffice(req, id)
    case req @ GET -> Root / "onlyoffice" / "download" / UuidVar(id) => getOnlyofficeDownload(req, id)
    case req @ POST -> Root / "onlyoffice" / "callback" / UuidVar(id) => postOnlyofficeCallback(req, id)
  }

  /** ログインしている人のエディタの設定。 */
  private def getFileOffice(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(s =>
      respond(files.node(Viewer.of(s), id, Access.View)) {
        (n, a) =>
          okJson(office.config(
            n,
            (s.userId.toString, s.user.name),
            a.canEdit && s.canWrite,
            Some(s.userId),
            n.parentId.map(p => s"/files/$p")
          ))
      }
    )

  /** Document Server が文書を取る（署名に入れた人・リンクに、いまも閲覧の権限があるときだけ）。 */
  private def getOnlyofficeDownload(req: Request[IO], id: UUID): IO[Response[IO]] =
    office.checkUrl(param(req, "t"), id, Signed.Download) match {
      case Left(e) => err(ErrorCode.OfficeTokenInvalid, e)
      case Right(t) => nodes.find(id).flatMap {
          case Some(n) if !n.isDir =>
            granteeOf(t).fold(IO.pure(false))(allows(_, n, Access.View)).ifM(
              Serve.node(req, files, n, download = true, "office"),
              err(ErrorCode.FileNotFound)
            )
          case _ => err(ErrorCode.FileNotFound)
        }
    }

  /** Document Server からの知らせ（2: 全員が閉じた、6: 強制保存 のときに保存する）。 */
  private def postOnlyofficeCallback(req: Request[IO], id: UUID): IO[Response[IO]] =
    office.checkUrl(param(req, "t"), id, Signed.Callback) match {
      case Left(e) => rejected(ErrorCode.OfficeTokenInvalid, e, Status.Forbidden)
      case Right(t) =>
        sbirds.http.BodyLimit.limited(req, BodyMax.Default).as[Json].attempt.flatMap {
          case Left(_) => rejected(ErrorCode.OfficeCallbackInvalid, "本文が読めません", Status.BadRequest)
          case Right(raw) =>
            office.callbackBody(req, raw) match {
              case Left(e) => rejected(ErrorCode.OfficeTokenInvalid, e, Status.Forbidden)
              // 文書キー（ノードID_版）が URL のノードのものか（ほかの文書の知らせを使い回させない）
              case Right(b) if !b.hcursor.get[String]("key").exists(_.startsWith(s"${id}_")) =>
                rejected(ErrorCode.OfficeCallbackInvalid, "文書キーが一致しません", Status.BadRequest)
              case Right(b) => callback(id, t, b)
            }
        }
    }

  private def callback(id: UUID, t: Json, b: Json): IO[Response[IO]] = {
    val c = b.hcursor
    val status = c.get[Int]("status").getOrElse(0)
    // 2: 全員が閉じた（保存する）、6: 強制保存。それ以外（1: 編集中、4: 変更なしで閉じた など）は何もしない
    (status, c.get[String]("url").toOption) match {
      case (2 | 6, Some(url)) =>
        val trigger = if status == 6 then "forcesave" else "closed"
        nodes.find(id).flatMap {
          case None => rejected(ErrorCode.FileNotFound, s"保存する文書がありません: $id", Status.Ok)
          case Some(n) =>
            saver(t, b, n).flatMap {
              case None => IO.pure(Left(AppError(ErrorCode.EditPermissionRequired)))
              case Some(actor) => office.save(n, url, actor)
            }.flatMap {
              case Right(_) =>
                Metrics.count("skawau.office.saved", "result" -> "ok", "trigger" -> trigger) *> dsReply(0)
              case Left(f) =>
                Metrics.count("skawau.office.saved", "result" -> "error", "trigger" -> trigger) *>
                  Log.report(ErrorCode.OfficeSaveFailed, f.message) *> dsReply(1, f.message)
            }
        }
      case (2 | 6, None) => rejected(ErrorCode.OfficeCallbackInvalid, "url がありません", Status.Ok)
      case _ => dsReply(0)
    }
  }

  /** エディタの利用者（ログインしている人か、公開リンク）。 */
  private enum Grantee {
    case User(id: UUID)
    case Link(shareId: UUID)
  }

  /** 署名（URL の t）に入れた、エディタを開いた人・リンク。 */
  private def granteeOf(t: Json): Option[Grantee] = {
    val c = t.hcursor
    c.get[Option[UUID]]("actor").toOption.flatten.map(Grantee.User(_))
      .orElse(c.get[Option[UUID]]("sid").toOption.flatten.map(Grantee.Link(_)))
  }

  /**
   * 保存して記録する人。Document Server が知らせてきた編集した人（users）と、エディタを開いた人（URL の署名. 編集を許したときだけ）のうち、
   * いまも編集の権限がある最初の人。いなければ None（共有を外したあとは保存させない）。
   * 文書キーは全員で同じなので、Document Server は最初に開いた人の知らせの URL を使い続ける。その人の権限だけで決めると、
   * その人の共有を外したときに、ほかの人の編集まで保存できなくなるため、実際に編集した人も見る。
   */
  private def saver(t: Json, b: Json, n: Node): IO[Option[Actor]] = {
    val editors = b.hcursor.get[List[String]]("users").getOrElse(Nil).flatMap(OfficeService.parseUserId).map {
      case Left(u) => Grantee.User(u)
      case Right(sid) => Grantee.Link(sid)
    }
    val opener = granteeOf(t).filter(_ => t.hcursor.get[Boolean]("edit").contains(true))
    firstM((editors ++ opener).distinct)(allows(_, n, Access.Edit)).map(_.map {
      case Grantee.User(u) => Actor(Some(u), "office")
      case Grantee.Link(_) => Actor(None, "office")
    })
  }

  private def firstM[A](xs: List[A])(p: A => IO[Boolean]): IO[Option[A]] = xs match {
    case Nil => IO.pure(None)
    case h :: rest => p(h).ifM(IO.pure(Some(h)), firstM(rest)(p))
  }

  /** その人・そのリンクに、いまも need の権限があるか。 */
  private def allows(g: Grantee, n: Node, need: Access): IO[Boolean] = g match {
    case Grantee.User(uid) => sessions.sessionFor(uid).flatMap {
        case Some(s) if !s.user.disabled => nodes.access(Viewer.of(s), n.id).map(_.exists(_._2 >= need))
        case _ => IO.pure(false)
      }
    case Grantee.Link(sid) => shares.findActive(sid).map(_.exists(sh =>
        sh.kind == ShareKind.Link && (sh.nodeId == n.id || n.ancestors.contains(sh.nodeId)) &&
          (if need == Access.View then sh.permission != Perm.Upload else sh.permission == Perm.Edit)
      ))
  }

  /** 断った知らせを、コード付きでログに出して Document Server に返す。 */
  private def rejected(code: ErrorCode, detail: String, status: Status): IO[Response[IO]] =
    Log.report(code, detail) *> dsReply(1, detail).map(_.withStatus(status))

  /** Document Server への応答（error が 0 なら成功）。 */
  private def dsReply(error: Int, message: String = ""): IO[Response[IO]] =
    Ok(Json.obj("error" -> error.asJson).deepMerge(if message.isEmpty then Json.obj()
    else Json.obj("message" -> message.asJson)))

}

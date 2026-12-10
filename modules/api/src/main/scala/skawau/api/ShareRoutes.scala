package skawau.api

import sbirds.shared.AppError
import cats.effect.*
import cats.syntax.all.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import sbirds.auth.{Crypto, IdpDirectory}
import skawau.auth.Passwords
import skawau.core.*
import skawau.db.*
import skawau.shared.*

import java.util.UUID

/** 共有（ユーザー・グループ・公開リンク）と共有の相手の候補の REST API。 */
final class ShareRoutes(files: FileService,
                        nodes: NodeStore,
                        shares: ShareStore,
                        activity: ActivityStore,
                        users: UserStore,
                        notifier: Notifier,
                        idp: IdpDirectory,
                        val sessions: SessionAuth,
                        cfg: ApiConfig) extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "sharees" => getSharees(req)
    case req @ GET -> Root / "api" / "files" / UuidVar(id) / "shares" => getFileShares(req, id)
    case req @ POST -> Root / "api" / "files" / UuidVar(id) / "shares" => postFileShares(req, id)
    case req @ PATCH -> Root / "api" / "shares" / UuidVar(id) => patchShare(req, id)
    case req @ DELETE -> Root / "api" / "shares" / UuidVar(id) => deleteShare(req, id)
  }

  private def getSharees(req: Request[IO]): IO[Response[IO]] =
    authed(req)(s =>
      // 外部の人には社内の人・グループを見せない（共有もできないので候補は要らない）
      if s.isGuest then Ok(ShareeDto(Nil, Nil))
      else {
        val q = param(req, "q").getOrElse("")
        // IdP にいて、まだ skawau にログインしたことのない人も候補に出す（先に登録して、ほかの利用者と同じに扱う）
        idp.preload(q)(u => users.preRegister(u.sub, u.name, u.email)) *>
          users.sharees(q, s.userId).flatMap(Ok(_))
      }
    )

  private def getFileShares(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(s =>
      respond(files.node(Viewer.of(s), id, Access.View))((n, a) =>
        if a == Access.Owner then shares.forNode(n.id, cfg.publicUrl).flatMap(Ok(_)) else Ok(List.empty[ShareDto])
      )
    )

  private def postFileShares(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(s =>
      body[CreateShareReq](req)(r =>
        respond(files.node(Viewer.of(s), id, Access.Owner))((n, _) => createShare(s, n, r))
      )
    )

  private def patchShare(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(s =>
      body[UpdateShareReq](req)(r =>
        // 変更は所有者の権限で（外部の人は自分のものでも view なので、あとからゲストになった人は変えられない）
        withShare(s, id, Access.Owner) {
          (sh, n) =>
            {
              val perm = r.permission.map(_.trim)
              val pw = r.password.map(p => Shares.password(p).map(Passwords.hash))
              (
                validPermission(sh.kind, n, perm.getOrElse(sh.permission)),
                r.expiresAt.traverse(e => Dates.parse(Some(e), "期限")),
                r.label.traverse(l => Shares.label(l))
              ).tupled match {
                case Left(f) => fail(f)
                case Right(_, exp, label) =>
                  shares.update(sh.id, perm, pw.filter(_ => sh.kind == ShareKind.Link), exp, label) *>
                    shares.dto(sh.id, cfg.publicUrl).flatMap(d => Ok(d.get))
              }
            }
        }
      )
    )

  private def deleteShare(req: Request[IO], id: UUID): IO[Response[IO]] =
    authed(req)(s =>
      // 外すのは、外部の人になった所有者にも許す（見せる範囲が狭まるだけなので）
      withShare(s, id, Access.View) {
        (sh, n) =>
          shares.delete(sh.id) *>
            nodes.event(n, Actor.of(s), EventKind.Unshared, Json.obj("kind" -> sh.kind.asJson)) *> NoContent()
      }
    )

  /** ノードの所有者だけが操作できる。need は所有者に求める権限（Owner なら外部の人は外れる）。 */
  private def withShare(s: AuthSession, id: UUID, need: Access)(f: (ShareRow, Node) => IO[Response[IO]])
    : IO[Response[IO]] =
    shares.find(id).flatMap {
      case None => err(ErrorCode.ShareNotFound)
      case Some(sh) => files.node(Viewer.of(s), sh.nodeId, need).flatMap {
          case Right((n, _)) if n.ownerId == s.userId => f(sh, n)
          case Left(e) if e.code == ErrorCode.OwnerOnly => fail(e)
          case _ => err(ErrorCode.ShareNotFound)
        }
    }

  private def validPermission(kind: String, n: Node, p: String): Either[AppError, Unit] = p match {
    case "view" | "edit" => Right(())
    case "upload" if kind == ShareKind.Link && n.isDir => Right(())
    case "upload" => Left(AppError(ErrorCode.UploadOnlyNeedsFolderLink))
    case _ => Left(AppError(ErrorCode.SharePermInvalid))
  }

  /** ユーザーへの共有の相手（いて、無効にされていないこと）。 */
  private def validTarget(kind: String, uid: Option[UUID]): IO[Either[AppError, Unit]] =
    uid.filter(_ => kind == ShareKind.User).fold(IO.pure(Right(()): Either[AppError, Unit]))(u =>
      users.find(u).map {
        case None => Left(AppError(ErrorCode.ShareTargetNotFound))
        case Some(x) if x.disabled => Left(AppError(ErrorCode.ShareTargetDisabled))
        case Some(_) => Right(())
      }
    )

  private def createShare(s: AuthSession, n: Node, r: CreateShareReq): IO[Response[IO]] =
    if n.isRoot then err(ErrorCode.RootNotShareable)
    else {
      val target: Either[AppError, (Option[UUID], Option[UUID])] = r.kind match {
        case ShareKind.User if r.userId.contains(s.userId) => Left(AppError(ErrorCode.ShareWithSelf))
        case ShareKind.User => r.userId.toRight(AppError(ErrorCode.ShareUserIdRequired)).map(u => (Some(u), None))
        case ShareKind.Group => r.groupId.toRight(AppError(ErrorCode.ShareGroupIdRequired)).map(g => (None, Some(g)))
        case ShareKind.Link => Right((None, None))
        case _ => Left(AppError(ErrorCode.ShareKindInvalid))
      }
      (
        target,
        validPermission(r.kind, n, r.permission),
        Dates.parse(r.expiresAt, "期限"),
        r.label.flatTraverse(Shares.label)
      ).tupled match {
        case Left(f) => fail(f)
        case Right(((uid, gid), _, exp, label)) =>
          val token = Option.when(r.kind == ShareKind.Link)(Crypto.randomToken(Shares.TokenBytes))
          val pw = r.password.flatMap(Shares.password).filter(_ => r.kind == ShareKind.Link).map(Passwords.hash)
          validTarget(r.kind, uid).flatMap {
            case Left(f) => fail(f)
            case Right(_) =>
              shares.create(n.id, s.userId, r.kind, uid, gid, r.permission, token, pw, exp, label).flatMap {
                case Left(f) => fail(f)
                case Right(id) => created(s, n, r, id)
              }
          }
      }
    }

  /** 作った共有の記録・通知と応答。 */
  private def created(s: AuthSession, n: Node, r: CreateShareReq, id: UUID): IO[Response[IO]] =
    for {
      sh <- shares.find(id).map(_.get)
      _ <- nodes.event(
        n,
        Actor.of(s),
        EventKind.Shared,
        Json.obj("kind" -> r.kind.asJson, "permission" -> r.permission.asJson)
      )
      to <- shares.recipients(sh)
      link = if n.isDir then s"/files/${n.id}" else s"/view/${n.id}"
      _ <- notifier.notify(
        to,
        NotificationKind.Shared,
        s"${s.user.name} さんが「${n.name}」を共有しました",
        Perm.label(r.permission),
        Some(link),
        Some(s.userId)
      )
      _ <- activity.audit(
        Some(s.userId),
        s.viaString,
        "share.create",
        Some(n.id.toString),
        Json.obj("kind" -> r.kind.asJson)
      )
      _ <- sbirds.observe.Metrics.count(
        "skawau.shares.created",
        "kind" -> r.kind,
        "permission" -> r.permission,
        "via" -> s.viaString
      )
      d <- shares.dto(id, cfg.publicUrl)
      res <- Created(d.get)
    } yield res
}

/** 共有の入力の決まり（作成・変更・公開リンクのパスワードの確認でそろえる）。 */
object Shares {

  /** 公開リンクのトークンのバイト数（144 ビット. Base64URL で 24 文字）。アクセスログは 24 文字以上のパスの区切りを伏せるので、短くしないこと。 */
  val TokenBytes = 18

  /** メモ（ラベル）の長さの上限。 */
  val MaxLabel = 200

  /** パスワード（前後の空白を除く。空なら None = パスワードなし）。 */
  def password(p: String): Option[String] = Option(p).map(_.trim).filter(_.nonEmpty)

  /** メモ（前後の空白を除く。空なら None）。長すぎれば Left。 */
  def label(l: String): Either[AppError, Option[String]] =
    Option(l).map(_.trim).filter(_.nonEmpty) match {
      case Some(v) if v.length > MaxLabel => Left(AppError(ErrorCode.TextTooLong, s"メモは $MaxLabel 文字までです"))
      case other => Right(other)
    }
}

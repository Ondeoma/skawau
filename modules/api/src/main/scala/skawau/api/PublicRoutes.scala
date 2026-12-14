package skawau.api

import cats.effect.*
import cats.syntax.all.*
import io.circe.syntax.*
import org.http4s.*
import org.http4s.circe.CirceEntityCodec.*
import sbirds.auth.Crypto
import sbirds.shared.AppError
import sbirds.db.SharedCounter
import skawau.auth.{Passwords, Signed}
import skawau.core.*
import skawau.db.*
import skawau.shared.*

import java.time.Instant
import java.util.UUID
import scala.concurrent.duration.*

/**
 * 公開リンク（`/s/{token}` の画面が使う API）。パスワードつきのリンクは、正しいパスワードを送ると
 * そのリンクのパスだけに効く Cookie（署名つき、24時間）を渡す。
 * 権限: view（閲覧・ダウンロード）/ edit（加えてアップロード・フォルダの作成・Office の編集）/ upload（アップロードだけ。中身は見せない）。
 */
final class PublicRoutes(files: FileService,
                         nodes: NodeStore,
                         shares: ShareStore,
                         office: OfficeService,
                         notifier: Notifier,
                         failures: SharedCounter,
                         val sessions: SessionAuth,
                         cfg: ApiConfig,
                         clientKey: Request[IO] => Option[String] = _ => None) extends RouteSupport {

  val routes: HttpRoutes[IO] = HttpRoutes.of[IO] {
    case req @ GET -> Root / "api" / "public" / token => getPublic(req, token)
    case req @ POST -> Root / "api" / "public" / token / "auth" => postPublicAuth(req, token)
    case req @ GET -> Root / "api" / "public" / token / "folder" => getPublicFolder(req, token)
    case req @ GET -> Root / "api" / "public" / token / "content" => getPublicContent(req, token)
    case req @ GET -> Root / "api" / "public" / token / "zip" => getPublicZip(req, token)
    case req @ PUT -> Root / "api" / "public" / token / "upload" => putPublicUpload(req, token)
    case req @ POST -> Root / "api" / "public" / token / "folders" => postPublicFolders(req, token)
    case req @ GET -> Root / "api" / "public" / token / "office" => getPublicOffice(req, token)
    case req @ GET -> Root / "d" / token => getDirectDownload(req, token)
    case req @ POST -> Root / "d" / token => postDirectDownload(req, token)
  }

  private def getPublic(req: Request[IO], token: String): IO[Response[IO]] =
    link(token).flatMap {
      case None => err(ErrorCode.LinkNotFoundOrExpired)
      // パスワードを確かめるまでは、要ることと種類（ファイルかフォルダか）・権限だけを返す（名前・所有者・メモも守る）
      case Some((sh, n)) if !unlocked(req, sh) =>
        Ok(PublicInfoDto(token, "", n.isDir, 0L, None, sh.permission, "", None, true, LockedRoot, None))
      case Some((sh, n)) =>
        nodes.dto(ownerViewer(sh), n.id).flatMap(d =>
          Ok(PublicInfoDto(
            token,
            n.name,
            n.isDir,
            n.size,
            n.contentType,
            sh.permission,
            d.fold("")(_.owner.name),
            sh.expiresAt.map(_.toString),
            false,
            n.id,
            sh.label
          ))
        )
    }

  private def postPublicAuth(req: Request[IO], token: String): IO[Response[IO]] =
    body[PasswordReq](req)(r =>
      link(token).flatMap {
        case None => err(ErrorCode.LinkNotFound)
        // パスワードのないリンクは確かめる物がない（失敗として数えない）
        case Some((sh, _)) if sh.passwordHash.isEmpty => NoContent()
        case Some((sh, _)) =>
          withPassword(req, sh.id, sh.passwordHash.get, r.password)(NoContent().map(_.addCookie(linkCookie(token, sh))))
      }
    )

  /**
   * パスワードを確かめ、正しければ ok を返す。先に 1 回分を数えてから確かめ（並べて送って、上限を超えて試せないように）、
   * 正しければ数え直す。
   */
  private def withPassword(req: Request[IO], shareId: UUID, hash: String, password: String)(
    ok: => IO[Response[IO]]): IO[Response[IO]] = {
    val keys = failureKeys(req, shareId)
    keys.traverse((k, max) => failures.hit(k, FailureWindow).map(_ > max)).flatMap(over =>
      if over.exists(identity) then err(ErrorCode.LinkPasswordLocked)
      else
        verifyPassword(password, hash).flatMap {
          case None => err(ErrorCode.LinkBusy)
          case Some(true) => keys.traverse_((k, _) => failures.reset(k)) *> ok
          case Some(false) => IO.sleep(1.second) *> err(ErrorCode.LinkPasswordWrong)
        }
    )
  }

  /** パスワードを確かめたあとに渡す Cookie（そのリンクのパスだけに効く。24時間）。 */
  private def linkCookie(token: String, sh: ShareRow): ResponseCookie = {
    val value = Signed.sign(Signed.Link, cfg.appSecret)(
      "sid" -> sh.id.asJson,
      "ph" -> sh.passwordHash.map(passwordMark).asJson,
      "exp" -> Instant.now().plusSeconds(86400).getEpochSecond.asJson
    )
    ResponseCookie(
      cookieName(token),
      value,
      maxAge = Some(86400L),
      path = Some(cookiePath(token)),
      httpOnly = true,
      secure = cfg.cookieSecure,
      sameSite = Some(SameSite.Lax)
    )
  }

  private def getPublicFolder(req: Request[IO], token: String): IO[Response[IO]] =
    withLink(req, token, param(req, "id").flatMap(uuidOpt)) {
      (sh, root, n) =>
        if !n.isDir then err(ErrorCode.NotAFolder)
        else
          for {
            d <- nodes.dto(ownerViewer(sh), n.id).map(_.get)
            items <- if grant(sh).canRead then nodes.children(ownerViewer(sh), n.id) else IO.pure(Nil)
            names <- nodes.crumbs(ownerViewer(sh), List(n)).map(_.get(n.id).map(_._1).getOrElse(Nil))
            path = names.dropWhile(_.id != root.id)
            res <- Ok(FolderDto(asPublic(sh)(d), path, items.map(asPublic(sh)), inShare = true))
          } yield res
    }

  private def getPublicContent(req: Request[IO], token: String): IO[Response[IO]] =
    withLink(req, token, param(req, "id").flatMap(uuidOpt)) {
      (sh, _, n) =>
        if !grant(sh).canRead then err(ErrorCode.LinkDownloadNotAllowed)
        else if n.isDir then Serve.zip(files, List(n), n.name, actor.via)
        else {
          val dl = boolParam(req, "download")
          nodes.event(n, actor, EventKind.LinkDownloaded).whenA(dl) *> Serve.node(req, files, n, dl, actor.via)
        }
    }

  /**
   * 直接ダウンロードのリンク（`/d/{token}`）。開くとすぐダウンロードが始まる（フォルダは ZIP）。
   * パスワードつきのリンクと、ダウンロードできないリンク（アップロードだけ）は、公開リンクの画面へ送る。
   */
  private def getDirectDownload(req: Request[IO], token: String): IO[Response[IO]] =
    link(token).flatMap {
      case None => err(ErrorCode.LinkNotFoundOrExpired)
      case Some((sh, _)) if sh.passwordHash.isDefined || !grant(sh).canRead =>
        SeeOther(headers.Location(Uri(path = Uri.Path.unsafeFromString(s"/s/$token"))))
      case Some((_, n)) => direct(req, n)
    }

  /**
   * API から 1 回でダウンロードする（`POST /d/{token}`、本文は `{"password": "..."}`）。パスワードつきのリンクは
   * 正しいパスワードのときだけ返す（間違いの数え方・ロックは画面と同じ）。パスワードのないリンクは本文を見ない。
   */
  private def postDirectDownload(req: Request[IO], token: String): IO[Response[IO]] =
    link(token).flatMap {
      case None => err(ErrorCode.LinkNotFoundOrExpired)
      case Some((sh, _)) if !grant(sh).canRead => err(ErrorCode.LinkDownloadNotAllowed)
      case Some((sh, n)) => sh.passwordHash.fold(direct(req, n))(h =>
          body[PasswordReq](req)(r => withPassword(req, sh.id, h, r.password)(direct(req, n)))
        )
    }

  /** リンクの起点をそのままダウンロードさせる（フォルダは ZIP）。 */
  private def direct(req: Request[IO], n: Node): IO[Response[IO]] =
    if n.isDir then Serve.zip(files, List(n), n.name, actor.via)
    else nodes.event(n, actor, EventKind.LinkDownloaded) *> Serve.node(req, files, n, true, actor.via)

  private def getPublicZip(req: Request[IO], token: String): IO[Response[IO]] =
    withLink(req, token, None) {
      (sh, root, _) =>
        if !grant(sh).canRead then err(ErrorCode.LinkDownloadNotAllowed)
        else
          nodes.findMany(idsParam(req, "ids").take(MaxZipItems)).map(_.filter(n =>
            n.id == root.id || n.ancestors.contains(root.id)
          )).flatMap { ns =>
            val items = if ns.isEmpty then List(root) else ns
            Serve.zip(files, items, root.name, actor.via)
          }
    }

  private def putPublicUpload(req: Request[IO], token: String): IO[Response[IO]] =
    withLink(req, token, param(req, "dir").flatMap(uuidOpt)) {
      (sh, _, dir) =>
        (param(req, "name"), grant(sh).canUpload && dir.isDir) match {
          case (_, false) => err(ErrorCode.LinkUploadNotAllowed)
          case (None, _) => err(ErrorCode.NameParamRequired)
          case (Some(name), _) =>
            val rel = if grant(sh).canEdit then param(req, "path").map(Names.segments).getOrElse(Nil) else Nil
            // リンクごとに同時の本数を絞り、1 ファイルの上限も PUBLIC_UPLOAD_MAX_MB にする（容量は所有者のもの）
            val received = uploading.guard(sh.id)(IO.pure(Left(AppError(ErrorCode.LinkUploadBusy))))(
              files.receiveFor(req, sh.ownerId, max = cfg.publicUploadMaxBytes)(tmp =>
                files.upload(actor, ownerViewer(sh), dir.id, rel, name, tmp, OnConflict.Rename)
              )
            )
            respond(received) { n =>
              notifier.notify(
                List(sh.ownerId),
                NotificationKind.Uploaded,
                s"公開リンクから「${n.name}」がアップロードされました",
                sh.label.getOrElse(""),
                Some(s"/files/${n.parentId.getOrElse(dir.id)}"),
                None
              ) *>
                publicDto(sh, n)
            }
        }
    }

  private def postPublicFolders(req: Request[IO], token: String): IO[Response[IO]] =
    withLink(req, token, param(req, "dir").flatMap(uuidOpt)) {
      (sh, _, dir) =>
        if !grant(sh).canEdit then err(ErrorCode.LinkFolderCreateNotAllowed)
        else
          body[NameReq](req)(r =>
            respond(files.createFolder(actor, ownerViewer(sh), dir.id, r.name))(n =>
              publicDto(sh, n)
            )
          )
    }

  private def getPublicOffice(req: Request[IO], token: String): IO[Response[IO]] =
    withLink(req, token, param(req, "id").flatMap(uuidOpt)) {
      (sh, _, n) =>
        if !grant(sh).canRead then err(ErrorCode.LinkOpenNotAllowed)
        else
          okJson(office.config(
            n,
            (OfficeService.linkUserId(sh.id), "ゲスト"),
            grant(sh).canEdit,
            None,
            Some(s"/s/$token"),
            Some(sh.id)
          ))
    }

  private def cookieName(token: String) = "skawau_link_" + Crypto.hex(Crypto.sha256(token)).take(12)
  private def cookiePath(token: String) = s"/api/public/$token"

  /** Cookie に入れるパスワードの印（パスワードを変えたら、前のパスワードで得た Cookie は使えなくなる）。 */
  private def passwordMark(hash: String): String = Crypto.hex(Crypto.sha256(hash)).take(16)

  private def unlocked(req: Request[IO], sh: ShareRow): Boolean =
    sh.passwordHash.forall(h =>
      req.cookies.find(_.name == cookieName(sh.token.get)).exists(c =>
        Signed.verify(c.content, cfg.appSecret, Signed.Link).toOption.exists(j =>
          j.hcursor.get[UUID]("sid").contains(sh.id) && j.hcursor.get[String]("ph").contains(passwordMark(h))
        )
      )
    )

  // パスワードの総当たりを防ぐ。15分の間に、リンクと IP の組ごとに 10 回、リンクごとに 100 回まで間違えられる
  // （全ノードで共有して数える. ノードのメモリで数えると複数台の構成で上限がノードの数だけ増えるため）。
  // 組ごとの枠があるので、だれかが 10 回間違えても、ほかの IP の人は開ける（リンクごとの枠は、IP を変えながらの総当たりへの備え）。
  // IP の分からない要求（MCP の call_api が内部で呼ぶもの）はリンクごとの枠だけで数える。
  // ハッシュ（PBKDF2）の計算はノードごとに同時に4つまで（大量に送りつけて CPU を使い切らせないように）
  private val MaxFailures = 10
  private val MaxLinkFailures = 100
  private val FailureWindow = 15.minutes
  private def failureKeys(req: Request[IO], id: UUID): List[(String, Int)] =
    (s"link-password:$id" -> MaxLinkFailures) ::
      clientKey(req).map(ip => s"link-password:$id:$ip" -> MaxFailures).toList
  private val hashing = new java.util.concurrent.Semaphore(4)

  /**
   * パスワードを確かめる（混み合っていて計算できなければ None）。作成・変更では前後の空白を除いて保存するので、除いたものでも確かめる
   * （空白を除かずに保存していた以前のリンクのため、入力そのままでも確かめる）。
   */
  private def verifyPassword(password: String, hash: String): IO[Option[Boolean]] = IO.blocking {
    if hashing.tryAcquire(5, java.util.concurrent.TimeUnit.SECONDS) then
      try
        Some(Shares.password(password).exists(Passwords.verify(_, hash)) ||
          (password != password.trim && Passwords.verify(password, hash)))
      finally hashing.release()
    else None
  }

  // 同時にアップロードできる本数（リンクごと・ノードごと）
  private val uploading = new sbirds.http.KeyedGate[UUID](4)

  /** ZIP にまとめられる、選んだものの数。 */
  private val MaxZipItems = 1000

  /** パスワードを確かめる前に返す起点の ID（本当の ID は見せない）。 */
  private val LockedRoot = new UUID(0L, 0L)

  /** 有効なリンクと起点のノード（期限切れ・ごみ箱は 404。期限は DB の日付で判定する）。 */
  private def link(token: String): IO[Option[(ShareRow, Node)]] =
    shares.byToken(token).flatMap(_.flatTraverse(sh => nodes.find(sh.nodeId).map(_.map(sh -> _))))

  /** パスワードを確かめたうえで、リンクの範囲にあるノード（id が None なら起点）。 */
  private def withLink(req: Request[IO],
                       token: String,
                       id: Option[UUID])(f: (ShareRow, Node, Node) => IO[Response[IO]]): IO[Response[IO]] =
    link(token).flatMap {
      case None => err(ErrorCode.LinkNotFoundOrExpired)
      case Some((sh, _)) if !unlocked(req, sh) => err(ErrorCode.LinkPasswordRequired)
      case Some((sh, root)) =>
        id.filterNot(_ == root.id) match {
          case None => f(sh, root, root)
          case Some(i) => nodes.find(i).flatMap {
              case Some(n) if n.ancestors.contains(root.id) => f(sh, root, n)
              case _ => err(ErrorCode.FileNotFound)
            }
        }
    }

  private def grant(sh: ShareRow) = LinkGrant(sh.id, sh.nodeId, sh.ownerId, sh.permission)

  /** リンクで見せる形にする（所有者の情報は名前だけ、権限はリンクの権限）。 */
  private def asPublic(sh: ShareRow)(d: NodeDto): NodeDto =
    d.copy(perm = sh.permission, favorite = false, shared = false, hasLink = false, modifiedBy = None)

  private def ownerViewer(sh: ShareRow) = Viewer(sh.ownerId, Nil)

  /** リンクで見せるノードの応答。 */
  private def publicDto(sh: ShareRow, n: Node): IO[Response[IO]] =
    nodes.dto(ownerViewer(sh), n.id).flatMap(d => Ok(asPublic(sh)(d.get)))

  private val actor = Actor(None, "link")

}

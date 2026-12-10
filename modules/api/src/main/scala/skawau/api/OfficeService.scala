package skawau.api

import sbirds.shared.AppError
import cats.effect.*
import io.circe.Json
import io.circe.syntax.*
import org.http4s.*
import org.http4s.client.Client
import org.http4s.headers.Authorization
import sbirds.auth.Crypto
import skawau.auth.{Jwt, Signed}
import skawau.core.*
import sbirds.observe.{Metrics, Telemetry}
import skawau.shared.*

import java.time.Instant
import java.util.UUID

/**
 * ONLYOFFICE（Document Server）との連携。
 *
 *  1. 画面が `GET /api/files/{id}/office`（公開リンクは `/api/public/{token}/office?id=`）でエディタの設定を受け取り、
 *     Document Server の api.js の `DocsAPI.DocEditor` に渡す。設定は ONLYOFFICE_JWT_SECRET で署名する（`token`）。
 *  2. Document Server は設定の `document.url`（`/onlyoffice/download/{id}?t=…`）から文書を取る。`t` はこのサーバーが署名した期限付きの値
 *     （開いた人・リンクを入れ、取るときに権限を確かめ直す）。
 *  3. 編集が終わる（全員が閉じる）か保存ボタン（強制保存）で、Document Server が `editorConfig.callbackUrl`
 *     （`/onlyoffice/callback/{id}?t=…`）に知らせる。status 2・6 のときは `url` から新しい文書を取り、新しい版として保存する。
 *
 * 文書キー（document.key）は「ノードID_版」。保存のたびに版が進むので、次に開くと新しい文書として扱われる。
 */
final class OfficeService(files: FileService, http: Client[IO], cfg: ApiConfig) {

  def enabled: Boolean = cfg.office.isDefined

  def info: Option[OfficeInfoDto] =
    cfg.office.map(o =>
      OfficeInfoDto(o.url, FileKind.officeEdit.keys.toList.sorted, FileKind.officeView.keys.toList.sorted)
    )

  private def appUrl(o: OfficeConfig) = o.appUrl.stripSuffix("/")

  /** URL に付ける署名（このサーバーの APP_SECRET で署名する。Document Server の秘密とは別）。 */
  private def urlToken(use: String)(fields: (String, Json)*): String = Signed.sign(use, cfg.appSecret)(fields*)

  /**
   * エディタの設定。user は (ID, 名前)。canEdit は編集を許すか（形式が編集できなければ閲覧になる）。
   * actor は保存したときに記録する人（公開リンクは None で、link にリンクの共有 ID）。
   * 保存の知らせの URL には、編集を許したか・誰の権限か・期限を入れ、保存するときに権限がまだあるかを確かめ直す。
   */
  def config(n: Node,
             user: (String, String),
             canEdit0: Boolean,
             actor: Option[UUID],
             back: Option[String],
             link: Option[UUID] = None): Res[OfficeConfigDto] =
    (cfg.office, FileKind.officeType(n.name)) match {
      case (None, _) => IO.pure(Left(AppError(ErrorCode.OfficeNotConfigured)))
      case (_, None) => IO.pure(Left(AppError(ErrorCode.OfficeFormatUnsupported)))
      case (Some(o), Some(docType)) =>
        val canEdit = canEdit0 && FileKind.officeEditable(n.name)
        // Document Server は開いた直後に取るので、期限は短くする（控えておいた URL で、共有を外したあとも取れないように）
        val exp = Instant.now().plusSeconds(DownloadTtlSeconds).getEpochSecond
        val dl = s"${appUrl(o)}/onlyoffice/download/${n.id}?t=${urlToken(Signed.Download)(
            "fid" -> n.id.asJson,
            "actor" -> actor.asJson,
            "sid" -> link.asJson,
            "exp" -> exp.asJson
          )}"
        val cbExp = Instant.now().plusSeconds(7 * 86400).getEpochSecond
        val cb = s"${appUrl(o)}/onlyoffice/callback/${n.id}?t=${urlToken(Signed.Callback)(
            "fid" -> n.id.asJson,
            "actor" -> actor.asJson,
            "sid" -> link.asJson,
            "edit" -> canEdit.asJson,
            "exp" -> cbExp.asJson
          )}"
        val body = Json.obj(
          "document" -> Json.obj(
            "fileType" -> FileKind.ext(n.name).asJson,
            "key" -> s"${n.id}_${n.version}".asJson,
            "title" -> n.name.asJson,
            "url" -> dl.asJson,
            "permissions" -> Json.obj(
              "edit" -> canEdit.asJson,
              "download" -> true.asJson,
              "print" -> true.asJson,
              "comment" -> canEdit.asJson,
              "review" -> canEdit.asJson,
              "copy" -> true.asJson
            )
          ),
          "documentType" -> docType.asJson,
          "editorConfig" -> Json.obj(
            "callbackUrl" -> cb.asJson,
            "mode" -> (if canEdit then "edit" else "view").asJson,
            "lang" -> "ja".asJson,
            "region" -> "ja-JP".asJson,
            "user" -> Json.obj("id" -> user._1.asJson, "name" -> user._2.asJson),
            "customization" -> Json.obj(
              "forcesave" -> true.asJson,
              "compactHeader" -> true.asJson,
              "goback" ->
                back.fold(Json.Null)(b => Json.obj("url" -> s"${cfg.publicUrl}$b".asJson, "text" -> "フォルダに戻る".asJson))
            ).dropNullValues
          )
        )
        val signed = body.deepMerge(Json.obj("token" -> Jwt.sign(body, o.secret).asJson))
        // エディタを開いた数（編集・閲覧、ログインした人・公開リンク）
        Metrics.count(
          "skawau.office.opened",
          "mode" -> (if canEdit then "edit" else "view"),
          "via" -> (if link.isDefined then "link" else "user")
        )
          .as(Right(OfficeConfigDto(o.url, signed, n.name, canEdit, n.parentId)))
    }

  // ---------------------------------------------------------------- Document Server からの呼び出し

  /** URL の署名（用途 use）を確かめ、対象のノード ID と一致するか。 */
  def checkUrl(t: Option[String], id: UUID, use: String): Either[String, Json] =
    t.toRight("t がありません").flatMap(v =>
      Signed.verify(v, cfg.appSecret, use) match {
        case Left(e) => legacy(v, use).toRight(e)
        case ok => ok
      }
    ).flatMap(j => Either.cond(j.hcursor.get[UUID]("fid").contains(id), j, "対象が一致しません"))

  /**
   * 用途（use）を署名に入れる前に開いたエディタの、保存の知らせの URL（期限は 7 日。edit があるもの）。
   * 更新の直後に開いていたエディタの保存を失わないために受け付ける。
   */
  private def legacy(t: String, use: String): Option[Json] =
    Option.when(use == Signed.Callback)(Jwt.verify(t, cfg.appSecret).toOption).flatten.filter(j =>
      !j.hcursor.downField("use").succeeded && j.hcursor.downField("edit").succeeded
    )

  /**
   * 知らせの本文（Document Server の JWT を確かめる）。本文の `token`、または Authorization ヘッダー
   * （ペイロードの `payload` に本文）のどちらでも受け付ける。
   */
  def callbackBody(req: Request[IO], raw: Json): Either[String, Json] =
    cfg.office.toRight("ONLYOFFICE が設定されていません").flatMap { o =>
      raw.hcursor.get[String]("token").toOption match {
        case Some(t) => Jwt.verify(t, o.secret)
        case None =>
          req.headers.get[Authorization].collect { case Authorization(Credentials.Token(_, t)) => t }
            .toRight("署名がありません").flatMap(Jwt.verify(_, o.secret)).map(j =>
              j.hcursor.downField("payload").focus.getOrElse(j)
            )
      }
    }

  /** Document Server の公開の URL を、このサーバーから取りに行ける URL に置き換える。 */
  private def internal(url: String): String = cfg.office.fold(url) { o =>
    val pub = o.url.stripSuffix("/")
    val int = o.internalUrl.stripSuffix("/")
    if pub != int && url.startsWith(pub) then int + url.drop(pub.length) else url
  }

  /** 取りに行ってよい URL か（Document Server のものだけ。ほかのホスト・内部のアドレスへの要求に使わせない）。 */
  private def fromDocumentServer(uri: Uri): Boolean = cfg.office.exists { o =>
    def origin(u: Uri) = {
      val scheme = u.scheme.map(_.value.toString.toLowerCase)
      (scheme, u.host.map(_.value.toLowerCase), u.port.orElse(scheme.map(s => if s == "https" then 443 else 80)))
    }
    Uri.fromString(o.internalUrl).toOption.exists(i => origin(i) == origin(uri))
  }

  /** 編集した文書を取り込む（新しい版）。 */
  def save(n: Node, url: String, actor: Actor): Res[Node] =
    Telemetry.span("office.save", "node.id" -> n.id.toString)(Uri.fromString(internal(url)).left.map(e =>
      AppError(ErrorCode.OfficeUrlInvalid, e.message)
    ).filterOrElse(fromDocumentServer, AppError(ErrorCode.OfficeUrlNotAllowed)) match {
      case Left(f) => IO.pure(Left(f))
      case Right(uri) =>
        http.run(Request[IO](Method.GET, uri)).use { resp =>
          if !resp.status.isSuccess then
            IO.pure(Left(AppError(ErrorCode.OfficeFetchFailed, s"Document Server から文書を取れませんでした（${resp.status.code}）")))
          else
            files.room(n.ownerId, n.size).flatMap(room =>
              files.receive(resp.body, resp.contentLength, room)(tmp => files.writeTo(actor, n, tmp, EventKind.Updated))
            )
        }
    })

  /** Document Server が文書を取る URL の期限（秒）。 */
  private val DownloadTtlSeconds = 15L * 60
}

/** エディタの利用者の ID（Document Server の保存の知らせの users に入って戻ってくる）。 */
object OfficeService {

  /** 公開リンクのゲストの ID（リンクの共有 ID を入れ、保存のときにそのリンクの権限を確かめる）。 */
  def linkUserId(sid: UUID): String = s"link-$sid-${Crypto.randomToken(6)}"

  /** 利用者の ID から、ログインしている人（Left）か公開リンクの共有（Right）を取り出す。 */
  def parseUserId(id: String): Option[Either[UUID, UUID]] =
    if id.startsWith("link-") then scala.util.Try(UUID.fromString(id.drop(5).take(36))).toOption.map(Right(_))
    else scala.util.Try(UUID.fromString(id)).toOption.map(Left(_))
}

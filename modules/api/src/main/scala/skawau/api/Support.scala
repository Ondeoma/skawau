package skawau.api

import cats.effect.*
import cats.syntax.all.*
import fs2.Stream
import fs2.io.file.{Files, Path}
import org.http4s.Request
import skawau.shared.Bytes
import skawau.core.*
import sbirds.shared.AppError

import java.nio.charset.StandardCharsets
import scala.concurrent.duration.*

/**
 * ONLYOFFICE（Document Server）との連携の設定。
 * url はブラウザから見た Document Server、internalUrl はこのサーバーから見た Document Server（保存した文書の取得に使う）、
 * appUrl は Document Server から見たこのサーバー（文書の取得・保存の知らせ）、secret は Document Server の JWT_SECRET。
 */
final case class OfficeConfig(url: String, internalUrl: String, appUrl: String, secret: String)

final case class ApiConfig(adminGroups: Set[String],
                           guestGroups: Set[String] = Set.empty,
                           cookieSecure: Boolean,
                           publicUrl: String,
                           appSecret: String,
                           sessionTtl: FiniteDuration = 14.days,
                           cookieName: String = "skawau_session",
                           devLogin: Boolean = false,
                           maxUploadBytes: Long = 10L * 1024 * 1024 * 1024,
                           publicUploadMaxBytes: Long = 1024L * 1024 * 1024,
                           maxConcurrentUploads: Int = 64,
                           defaultQuota: Option[Long] = None,
                           versionsKept: Int = 30,
                           trashDays: Int = 30,
                           version: String = "dev",
                           office: Option[OfficeConfig] = None,
                           oauthClients: List[OAuthClient] = Nil)

/**
 * 認可を求める外部のサービス（OAUTH_CLIENTS で登録する）。redirectUri は完全一致で照合する。
 * scopes はそのサービスが求めてよいスコープ（read のほか、ファイルを置くサービス（skaka の録画）には write）。
 */
type OAuthClient = sbirds.oauth.OAuthClient
val OAuthClient = sbirds.oauth.OAuthClient

type Res[A] = IO[Either[AppError, A]]

/**
 * メモリに読み込む本文（JSON・フォーム）の上限。ファイルの中身は一時ファイルに流すので対象外（FileService.receive）。
 * ログインの要らない API（公開リンクのパスワード・OAuth）に大きな本文を送りつけて、メモリを使い切らせないようにする。
 */
object BodyLimit {
  val Default: Long = 2L * 1024 * 1024

  /** MCP は write_file の中身（テキスト）を JSON で受け取るので大きめにする。 */
  val Mcp: Long = 64L * 1024 * 1024

  final class TooLarge(val max: Long) extends RuntimeException(s"本文が大きすぎます（上限 ${Bytes.format(max)}）")

  /** 本文が max を超えたら TooLarge で止める要求にする（Content-Length が超えていれば読まずに止める）。 */
  def apply(req: Request[IO], max: Long = Default): Request[IO] =
    sbirds.http.BodyLimit.request(req, max)(new TooLarge(max))
}

/** MCP のツールが REST API を内部で呼ぶときに付けるヘッダー。 */
val McpHeader = "X-Skawau-Mcp"

/** 日付の入力（yyyy-MM-dd）。 */
object Dates {
  def parse(s: Option[String], what: String): Either[AppError, Option[java.time.LocalDate]] =
    s.map(_.trim).filter(_.nonEmpty) match {
      case None => Right(None)
      case Some(v) => scala.util.Try(
          java.time.LocalDate.parse(v)
        ).toOption.toRight(AppError(ErrorCode.DateFormatInvalid, s"$what は yyyy-MM-dd で指定してください")).map(Some(_))
    }
}

/** URL のパスのデコード（WebDAV のパスなど）。 */
object UrlPath {
  def decode(s: String): String = java.net.URLDecoder.decode(s.replace("+", "%2B"), StandardCharsets.UTF_8)
  def encodeSegment(s: String): String = java.net.URLEncoder.encode(s, StandardCharsets.UTF_8).replace("+", "%20")
}

/** 本文を一時ファイルに受け取る（ファイルのアップロード・アイコンで共通）。 */
object TempBody {

  /** limit を超えたら tooLarge（limit + 1 バイトまでしか読まない）。一時ファイルは f のあとで消す。 */
  def receive[A](body: Stream[IO, Byte], limit: Long)(tooLarge: => AppError)(f: Path => Res[A]): Res[A] =
    Files[IO].tempFile.use { tmp =>
      body.take(limit + 1).through(Files[IO].writeAll(tmp)).compile.drain *>
        Files[IO].size(tmp).flatMap(size => if size > limit then IO.pure(Left(tooLarge)) else f(tmp))
    }
}

/** 鍵（公開リンクなど）ごとに、同時に動かす処理の数を limit までにする（ノードのメモリで数える）。 */
final class InFlight[K](limit: Int) {
  private val counts = new java.util.concurrent.ConcurrentHashMap[K, Integer]()

  private def acquire(k: K): IO[Boolean] = IO {
    var ok = false
    counts.compute(
      k,
      (_, n) => {
        val cur = if n == null then 0 else n.intValue
        ok = cur < limit
        val next = if ok then cur + 1 else cur
        if next == 0 then null else Integer.valueOf(next)
      }
    )
    ok
  }

  private def release(k: K): IO[Unit] =
    IO(counts.computeIfPresent(k, (_, n) => if n.intValue <= 1 then null else Integer.valueOf(n.intValue - 1))).void

  /** 空きがあれば run、なければ busy。 */
  def guard[A](k: K)(busy: => IO[A])(run: => IO[A]): IO[A] =
    Resource.make(acquire(k))(ok => release(k).whenA(ok)).use(ok => if ok then run else busy)
}

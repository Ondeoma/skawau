package skawau.core

import java.time.{Duration, Instant, OffsetDateTime}
import scala.util.Try

/**
 * ファイルの有効期限の指定を読む。次のどちらかを受け付ける。
 *  - 日時（ISO 8601。時差を付ける）: `2026-12-31T18:00:00+09:00`・`2026-12-31T09:00:00Z`
 *  - 今からの長さ: `30m`（分）・`12h`（時間）・`7d`（日）
 */
object Expiry {

  /** 先の長さの上限（10年）。 */
  val MaxAhead: Duration = Duration.ofDays(3650)

  private val Relative = """(\d{1,6})([mhd])""".r

  def parse(s: String, now: Instant): Either[String, Instant] = {
    val at = s.trim.toLowerCase match {
      case Relative(n, u) =>
        val d = u match {
          case "m" => Duration.ofMinutes(n.toLong)
          case "h" => Duration.ofHours(n.toLong)
          case _ => Duration.ofDays(n.toLong)
        }
        Some(now.plus(d))
      case _ => Try(OffsetDateTime.parse(s.trim).toInstant).toOption
    }
    at match {
      case None => Left("有効期限は 2026-12-31T18:00:00+09:00 のような日時か、30m・12h・7d のような長さで指定してください")
      case Some(t) if !t.isAfter(now) => Left("有効期限は今より後にしてください")
      case Some(t) if t.isAfter(now.plus(MaxAhead)) => Left("有効期限は10年以内にしてください")
      case Some(t) => Right(t)
    }
  }

}

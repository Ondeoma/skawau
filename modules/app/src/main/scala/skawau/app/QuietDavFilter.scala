package skawau.app

import ch.qos.logback.classic.Level
import ch.qos.logback.classic.spi.ILoggingEvent
import ch.qos.logback.core.filter.Filter
import ch.qos.logback.core.spi.FilterReply

import scala.jdk.CollectionConverters.*

/**
 * アクセスログから、成功した WebDAV の PROPFIND を省く（logback.xml で使う）.
 * 同期ソフトは同じフォルダーを数秒おきに PROPFIND で調べ続けるので、そのまま残すとログの大半を占め、
 * journald と skorimako（OTLP で送る先）の負荷になる。失敗（4xx・5xx）とほかのメソッドは残す.
 * PROPFIND の件数と所要時間は、HttpTelemetry のメトリクスとスパンに残る.
 */
final class QuietDavFilter extends Filter[ILoggingEvent] {
  override def decide(e: ILoggingEvent): FilterReply =
    if QuietDavFilter.quiet(e.getLoggerName, e.getLevel, e.getMessage, status(e)) then FilterReply.DENY
    else FilterReply.NEUTRAL

  private def status(e: ILoggingEvent): Option[Int] =
    Option(e.getKeyValuePairs).flatMap(_.asScala.find(_.key == "http.response.status_code")).map(_.value).collect {
      case n: java.lang.Integer => n.intValue
    }
}

object QuietDavFilter {
  def quiet(logger: String, level: Level, message: String, status: Option[Int]): Boolean =
    logger == "access" && level == Level.INFO && message != null && message.startsWith("PROPFIND ") &&
      status.exists(s => s >= 200 && s < 300)
}

package skawau.app

import ch.qos.logback.classic.{Level, LoggerContext}
import ch.qos.logback.classic.spi.ILoggingEvent
import ch.qos.logback.core.read.ListAppender
import munit.FunSuite
import org.slf4j.LoggerFactory

import scala.jdk.CollectionConverters.*

/** アクセスログから、成功した WebDAV の PROPFIND だけを省く. */
class QuietDavFilterSpec extends FunSuite {

  test("成功した PROPFIND だけを省き、失敗とほかのメソッドは残す") {
    val ctx = LoggerFactory.getILoggerFactory.asInstanceOf[LoggerContext]
    val list = new ListAppender[ILoggingEvent]()
    list.setContext(ctx)
    val f = new QuietDavFilter()
    f.start()
    list.addFilter(f)
    list.start()
    val logger = ctx.getLogger("access")
    logger.addAppender(list)
    try {
      def access(method: String, status: Int): Unit = {
        val ev = if status >= 500 then logger.atWarn() else logger.atInfo()
        ev.addKeyValue("http.request.method", method).addKeyValue("url.path", "/dav/a")
          .addKeyValue("http.response.status_code", status).log(s"$method /dav/a $status 3ms")
      }
      access("PROPFIND", 207)
      access("PROPFIND", 401)
      access("PROPFIND", 500)
      access("GET", 200)
      logger.info("PROPFIND で始まるが状態のないもの")
      assertEquals(
        list.list.asScala.map(_.getFormattedMessage).toList,
        List("PROPFIND /dav/a 401 3ms", "PROPFIND /dav/a 500 3ms", "GET /dav/a 200 3ms", "PROPFIND で始まるが状態のないもの")
      )
    } finally logger.detachAppender(list)
  }

  test("ほかのロガーの INFO は省かない") {
    assert(!QuietDavFilter.quiet("skawau", Level.INFO, "PROPFIND /dav 207 1ms", Some(207)))
    assert(QuietDavFilter.quiet("access", Level.INFO, "PROPFIND /dav 207 1ms", Some(207)))
  }

  test("logback.xml の MAIN にフィルターが付いている") {
    val ctx = LoggerFactory.getILoggerFactory.asInstanceOf[LoggerContext]
    val main = ctx.getLogger(org.slf4j.Logger.ROOT_LOGGER_NAME).getAppender("MAIN")
    assert(main != null)
    assert(main.getCopyOfAttachedFiltersList.asScala.exists(_.isInstanceOf[QuietDavFilter]))
  }
}

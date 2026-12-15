package skawau.app

import munit.FunSuite
import sbirds.http.Spa
import skawau.api.OfficeConfig

/** 画面（index.html）の CSP. スクリプトだけを縛り、default-src は持たない（Document Server の iframe・通信・プレビューのため）. */
class SpaCspSpec extends FunSuite {

  private val html = "<html><head><script>var t = 1</script></head></html>"
  private val hash = Spa.inlineScriptHashes(html).mkString

  test("Document Server と RUM があるとき") {
    val office = OfficeConfig("https://office.example.com/ds/", "http://office:80", "http://app:8092", "s")
    assertEquals(
      Main.spaCsp(html, Some(office), Some("https://rum.example.com")),
      s"frame-ancestors 'self'; base-uri 'self'; object-src 'none'; script-src 'self' $hash " +
        "https://office.example.com https://rum.example.com"
    )
  }

  test("どちらも無いとき") {
    assertEquals(
      Main.spaCsp(html, None, None),
      s"frame-ancestors 'self'; base-uri 'self'; object-src 'none'; script-src 'self' $hash"
    )
  }
}

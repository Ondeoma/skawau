package skawau.api

import cats.effect.*
import cats.syntax.all.*
import fs2.Stream
import munit.CatsEffectSuite
import skawau.core.ErrorCode
import skawau.db.{NodeStore, UserStore}

import java.util.UUID

/** DB を使わない API の部品のテスト（アップロードの受け取り・同時の本数・返す型・エディタの利用者の ID）。 */
class ApiSpec extends CatsEffectSuite {

  private val cfg = ApiConfig(
    adminGroups = Set.empty,
    cookieSecure = false,
    publicUrl = "http://localhost",
    appSecret = "secret-0123456789abcdefghijklmnopqrs",
    maxUploadBytes = 100,
    maxConcurrentUploads = 1
  )

  // receive は容量を引数で受けるので、DB（ストア）は使わない
  private val files = new FileService(new NodeStore(null), new UserStore(null), None, cfg)

  /** 読まれたら失敗する本文（Content-Length で断ったときに本文を読まないことを確かめる）。 */
  private val untouchable: Stream[IO, Byte] = Stream.raiseError[IO](new AssertionError("本文を読んだ"))

  private def bytes(n: Int): Stream[IO, Byte] = Stream.emits(Array.fill[Byte](n)(1).toSeq)

  private def size: fs2.io.file.Path => Res[Long] = p => fs2.io.file.Files[IO].size(p).map(Right(_))

  test("Content-Length が上限を超えていれば、本文を読まずに 413") {
    files.receive(untouchable, declared = Some(101))(size).map(r =>
      assertEquals(r.left.map(_.code), Left(ErrorCode.FileTooLarge))
    )
  }

  test("Content-Length が残りの容量を超えていれば、本文を読まずに容量不足") {
    files.receive(untouchable, declared = Some(50), room = Some(10))(size).map(r =>
      assertEquals(r.left.map(_.code), Left(ErrorCode.QuotaExceeded))
    )
  }

  test("Content-Length がなくても、上限・残りの容量を超えたところで止める") {
    for {
      big <- files.receive(bytes(500))(size)
      _ = assertEquals(big.left.map(_.code), Left(ErrorCode.FileTooLarge))
      full <- files.receive(bytes(50), room = Some(10))(size)
      _ = assertEquals(full.left.map(_.code), Left(ErrorCode.QuotaExceeded))
      fine <- files.receive(bytes(10), room = Some(10))(size)
      _ = assertEquals(fine, Right(10L))
    } yield ()
  }

  test("同時に受け取る数を超えたら UploadBusy") {
    for {
      gate <- Deferred[IO, Unit]
      started <- Deferred[IO, Unit]
      first <- files.receive(bytes(1))(_ => started.complete(()) *> gate.get.as(Right(1L))).start
      _ <- started.get
      second <- files.receive(bytes(1))(size)
      _ = assertEquals(second.left.map(_.code), Left(ErrorCode.UploadBusy))
      _ <- gate.complete(())
      _ <- first.joinWithNever
      third <- files.receive(bytes(1))(size)
      _ = assertEquals(third, Right(1L))
    } yield ()
  }

  test("InFlight は鍵ごとに数え、終われば空く") {
    val f = new InFlight[String](2)
    for {
      gate <- Deferred[IO, Unit]
      running <- List.fill(2)(f.guard("a")(IO.pure("busy"))(gate.get.as("ok")).start).sequence
      _ <- IO.cede.replicateA_(10)
      _ <- f.guard("a")(IO.pure("busy"))(IO.pure("ok")).map(assertEquals(_, "busy"))
      _ <- f.guard("b")(IO.pure("busy"))(IO.pure("ok")).map(assertEquals(_, "ok"))
      _ <- gate.complete(())
      _ <- running.traverse_(_.joinWithNever)
      _ <- f.guard("a")(IO.pure("busy"))(IO.pure("ok")).map(assertEquals(_, "ok"))
    } yield ()
  }

  test("テキストの種類（JS・CSS・HTML など）は text/plain で返す") {
    assertEquals(Serve.contentType("a.js"), "text/plain")
    assertEquals(Serve.contentType("a.css"), "text/plain")
    assertEquals(Serve.contentType("a.html"), "text/plain")
    assertEquals(Serve.contentType("a.png"), "image/png")
    assertEquals(Serve.contentType("a.pdf"), "application/pdf")
  }

  test("公開リンクのゲストの ID からリンクの共有 ID を取り出せる") {
    val sid = UUID.randomUUID()
    val uid = UUID.randomUUID()
    assertEquals(OfficeService.parseUserId(OfficeService.linkUserId(sid)), Some(Right(sid)))
    assertEquals(OfficeService.parseUserId(uid.toString), Some(Left(uid)))
    assertEquals(OfficeService.parseUserId("link-xyz"), None)
  }

  test("共有のパスワード・メモの決まり") {
    assertEquals(Shares.password("  pw  "), Some("pw"))
    assertEquals(Shares.password("   "), None)
    assertEquals(Shares.label(" memo "), Right(Some("memo")))
    assertEquals(Shares.label("x" * (Shares.MaxLabel + 1)).left.map(_.code), Left(ErrorCode.TextTooLong))
  }
}

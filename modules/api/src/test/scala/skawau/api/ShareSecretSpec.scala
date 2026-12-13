package skawau.api

import sbirds.db.*
import cats.effect.*
import cats.syntax.all.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import munit.CatsEffectSuite
import sbirds.http.SecretRewrap
import skawau.auth.SecretBox
import skawau.core.{Actor, User}
import skawau.db.{NodeStore, ShareStore, UserStore}

import java.nio.charset.StandardCharsets.UTF_8
import java.security.{MessageDigest, SecureRandom}
import java.util.{Base64, UUID}
import javax.crypto.Cipher
import javax.crypto.spec.{GCMParameterSpec, SecretKeySpec}

/**
 * 公開リンクのトークンを平文で持たない（引くためのハッシュと、表示し直すための暗号文）.
 * TEST_DATABASE_URL がなければ飛ばす（例: jdbc:postgresql://localhost:54340/skawau_test）.
 */
class ShareSecretSpec extends CatsEffectSuite {

  private val cfg: Option[DbConfig] = sys.env.get("TEST_DATABASE_URL").map(url =>
    DbConfig(
      url,
      sys.env.getOrElse("TEST_DATABASE_USER", "skawau"),
      sys.env.getOrElse("TEST_DATABASE_PASSWORD", "skawau")
    )
  )

  private val xaFixture = ResourceSuiteLocalFixture(
    "xa",
    cfg.fold(Resource.eval(IO.raiseError[doobie.Transactor[IO]](new RuntimeException("no db"))))(c =>
      Resource.eval(Database.migrate(c)) *> Database.transactor(c)
    )
  )

  override def munitFixtures = if cfg.isDefined then List(xaFixture) else Nil

  private val secret = "test-secret-0123456789abcdefghijk"
  private val box = SecretBox(secret)

  private final case class Env(xa: doobie.Transactor[IO], users: UserStore, nodes: NodeStore, shares: ShareStore)

  private def withDb(name: String)(body: Env => IO[Unit]): Unit =
    test(name) {
      if cfg.isEmpty then IO(assume(false, "TEST_DATABASE_URL が未設定"))
      else {
        val xa = xaFixture()
        body(Env(xa, new UserStore(xa), new NodeStore(xa), new ShareStore(xa, box)))
      }
    }

  /** 共有するフォルダ（所有者と、そのフォルダの ID）. */
  private def folder(e: Env): IO[(User, UUID)] =
    for {
      u <- e.users.upsert(s"test:${UUID.randomUUID()}", "所有者", None, None)
      root <- e.nodes.root(u.id)
      dir <- e.nodes.createFolder(root, "公開", Actor(Some(u.id), "web")).map(_.toOption.get)
    } yield (u, dir.id)

  /** 前の版の lib の形（v1: 鍵は SHA-256(salt + secret)、AAD なし）. */
  private def v1(plain: String): String = {
    val key = MessageDigest.getInstance("SHA-256").digest(("skawau-secret-box:" + secret).getBytes(UTF_8))
    val iv = new Array[Byte](12)
    new SecureRandom().nextBytes(iv)
    val c = Cipher.getInstance("AES/GCM/NoPadding")
    c.init(Cipher.ENCRYPT_MODE, new SecretKeySpec(key, "AES"), new GCMParameterSpec(128, iv))
    "v1:" + Base64.getEncoder.encodeToString(iv ++ c.doFinal(plain.getBytes(UTF_8)))
  }

  private def raw(e: Env, id: UUID) =
    sql"select token, token_hash, token_enc from share where id = $id"
      .query[(Option[String], Option[String], Option[String])].unique.transact(e.xa)

  withDb("公開リンクのトークンは平文で持たず、ハッシュで引け、画面には表示し直せる") { e =>
    val token = UUID.randomUUID().toString
    for {
      f <- folder(e)
      (u, dir) = f
      id <- e.shares.create(dir, u.id, "link", None, None, "view", Some(token), None, None, None).map(_.toOption.get)
      r <- raw(e, id)
      _ = assertEquals((r._1, r._2), (None, Some(sbirds.auth.SecretBox.hash(token))))
      _ = assert(r._3.exists(_.startsWith(box.currentPrefix)) && !r._3.exists(_.contains(token)), r.toString)
      _ <- e.shares.byToken(token).map(s => assertEquals(s.map(x => (x.id, x.token)), Some((id, Some(token)))))
      _ <- e.shares.byToken(token + "x").map(s => assertEquals(s, None))
      _ <- e.shares.find(id).map(s => assertEquals(s.flatMap(_.token), Some(token)))
      dto <- e.shares.dto(id, "https://files.example.com").map(_.get)
      _ = assertEquals((dto.token, dto.url), (Some(token), Some(s"https://files.example.com/s/$token")))
      // 別の行の暗号文を写しても開けない（文脈が違う）
      other <- e.shares.create(dir, u.id, "link", None, None, "view", Some("other-" + token), None, None, None)
        .map(_.toOption.get)
      _ <- sql"update share set token_enc = (select token_enc from share where id = $other) where id = $id".update.run
        .transact(e.xa)
      _ <- e.shares.find(id).map(s => assertEquals(s.flatMap(_.token), None))
      // 引くのはハッシュなので、受け取った値で開ける
      _ <- e.shares.byToken(token).map(s => assertEquals(s.flatMap(_.token), Some(token)))
    } yield ()
  }

  withDb("前の版の平文のトークン・v1 の暗号文を、起動のときの書き直しで移し、同じリンクとして使える") { e =>
    val (plain, old) = (UUID.randomUUID().toString, UUID.randomUUID().toString)
    val (plainId, oldId) = (UUID.randomUUID(), UUID.randomUUID())
    for {
      f <- folder(e)
      (u, dir) = f
      _ <- sql"""insert into share (id, node_id, owner_id, kind, permission, token)
                 values ($plainId, $dir, ${u.id}, 'link', 'view', $plain)""".update.run.transact(e.xa)
      _ <- sql"""insert into share (id, node_id, owner_id, kind, permission, token_hash, token_enc)
                 values ($oldId, $dir, ${u.id}, 'link', 'view', ${sbirds.auth.SecretBox.hash(old)}, ${v1(
          old
        )})""".update.run
        .transact(e.xa)
      // 移す前も使える
      _ <- e.shares.byToken(plain).map(s => assertEquals(s.map(_.id), Some(plainId)))
      _ <- e.shares.find(oldId).map(s => assertEquals(s.flatMap(_.token), Some(old)))
      // 起動のときの処理（平文を移してから、v1 を v2 に書き直す）
      _ <- Secrets.migrate(e.xa, new JobLock(e.xa, "test-secrets"), box)
      p <- raw(e, plainId)
      _ = assertEquals((p._1, p._2), (None, Some(sbirds.auth.SecretBox.hash(plain))))
      _ = assert(p._3.exists(_.startsWith(box.currentPrefix)), p.toString)
      o <- raw(e, oldId)
      _ = assert(o._3.exists(_.startsWith(box.currentPrefix)), o.toString)
      _ <- e.shares.byToken(plain).map(s => assertEquals(s.map(x => (x.id, x.token)), Some((plainId, Some(plain)))))
      _ <- e.shares.find(plainId).map(s => assertEquals(s.flatMap(_.token), Some(plain)))
      _ <- e.shares.find(oldId).map(s => assertEquals(s.flatMap(_.token), Some(old)))
      // もう一度動かしても変わらない
      again <- Secrets.plains.traverse(SecretRewrap.plain(e.xa, box, _))
      _ = assertEquals(again.map(_.done).sum, 0)
    } yield ()
  }
}

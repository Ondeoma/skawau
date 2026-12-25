package skawau.db

import sbirds.db.*
import sbirds.shared.AppError
import cats.effect.*
import cats.syntax.all.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import skawau.core.*
import skawau.shared.Perm

import java.util.UUID

/** DB を使うテスト。TEST_DATABASE_URL がなければ飛ばす（例: jdbc:postgresql://localhost:54340/skawau_test）。 */
class StoreSpec extends sbirds.testkit.DbSuite("skawau") {

  private final case class Env(xa: doobie.Transactor[IO], users: UserStore, nodes: NodeStore, shares: ShareStore)

  private def withEnv(name: String)(body: Env => IO[Unit]): Unit =
    withDb(name)(xa =>
      body(Env(
        xa,
        new UserStore(xa),
        new NodeStore(xa),
        new ShareStore(xa, new sbirds.auth.SecretBox("test-secret-0123456789abcdefghijk", "skawau-secret-box:"))
      ))
    )

  private def user(e: Env, name: String): IO[User] = e.users.upsert(s"test:${UUID.randomUUID()}", name, None, None)
  private def actor(u: User) = Actor(Some(u.id), "web")
  private def blob(size: Long = 10) =
    BlobInfo(s"files/${UUID.randomUUID()}", size, "text/plain", UUID.randomUUID().toString)
  private def ok[A](io: IO[Either[AppError, A]]): IO[A] = io.map(_.fold(e => fail(e.message), identity))

  withEnv("フォルダ・ファイルの作成、同じ名前は大文字小文字を区別せず拒否") { e =>
    for {
      u <- user(e, "所有者")
      root <- e.nodes.root(u.id)
      root2 <- e.nodes.root(u.id)
      _ = assertEquals(root.id, root2.id)
      dir <- ok(e.nodes.createFolder(root, "資料", actor(u)))
      _ = assertEquals(dir.ancestors, List(root.id))
      f <- ok(e.nodes.createFile(dir, "a.txt", blob(), actor(u)))
      _ = assertEquals(f.ancestors, List(root.id, dir.id))
      dup <- e.nodes.createFile(dir, "A.TXT", blob(), actor(u))
      _ = assert(dup.left.exists(_.status == 409))
      p <- e.nodes.path(f)
      _ = assertEquals(p, "/資料/a.txt")
    } yield ()
  }

  withEnv("共有の権限は祖先から引き継がれ、グループでも効く") { e =>
    for {
      a <- user(e, "共有する人")
      b <- user(e, "受け取る人")
      c <- user(e, "グループの人")
      _ <- e.users.syncGroups(c.id, List(s"g-${UUID.randomUUID()}"))
      gc <- e.users.withGroups(c.id).map(_.get._2)
      root <- e.nodes.root(a.id)
      dir <- ok(e.nodes.createFolder(root, "共有", actor(a)))
      sub <- ok(e.nodes.createFolder(dir, "中", actor(a)))
      f <- ok(e.nodes.createFile(sub, "x.txt", blob(), actor(a)))
      vb = Viewer(b.id, Nil)
      vc = Viewer(c.id, gc.map(_.id))
      none <- e.nodes.access(vb, f.id)
      _ = assertEquals(none, None)
      _ <- ok(e.shares.create(dir.id, a.id, "user", Some(b.id), None, "view", None, None, None, None))
      _ <- ok(e.shares.create(sub.id, a.id, "group", None, Some(gc.head.id), "edit", None, None, None, None))
      ab <- e.nodes.access(vb, f.id)
      _ = assertEquals(ab.map(_._2), Some(Access.View))
      ac <- e.nodes.access(vc, f.id)
      _ = assertEquals(ac.map(_._2), Some(Access.Edit))
      acd <- e.nodes.access(vc, dir.id)
      _ = assertEquals(acd, None) // グループには中のフォルダだけを共有した
      sw <- e.nodes.sharedWithMe(vb)
      _ = assertEquals(sw.map(_._1.id), List(dir.id))
      cs <- e.nodes.crumbs(vb, List(f))
      _ = assertEquals(cs(f.id)._1.map(_.id), List(dir.id, sub.id, f.id)) // 共有の起点から
      _ = assert(cs(f.id)._2)
    } yield ()
  }

  withEnv("外部の人は自分の持ち物も見るだけで、共有されたものは共有の権限どおり") { e =>
    for {
      a <- user(e, "共有する人")
      g <- user(e, "外部の人")
      groot <- e.nodes.root(g.id)
      vg = Viewer(g.id, Nil, guest = true)
      own <- e.nodes.access(vg, groot.id)
      _ = assertEquals(own.map(_._2), Some(Access.View))
      root <- e.nodes.root(a.id)
      dir <- ok(e.nodes.createFolder(root, "外部と共有", actor(a)))
      _ <- ok(e.shares.create(dir.id, a.id, "user", Some(g.id), None, "edit", None, None, None, None))
      ad <- e.nodes.access(vg, dir.id)
      _ = assertEquals(ad.map(_._2), Some(Access.Edit))
      dto <- e.nodes.dto(vg, groot.id)
      _ = assertEquals(dto.map(_.perm), Some(Perm.View))
    } yield ()
  }

  withEnv("移動で子孫の祖先を付け替え、自分の中へは移せない") { e =>
    for {
      u <- user(e, "移動")
      root <- e.nodes.root(u.id)
      a <- ok(e.nodes.createFolder(root, "A", actor(u)))
      b <- ok(e.nodes.createFolder(root, "B", actor(u)))
      c <- ok(e.nodes.createFolder(a, "C", actor(u)))
      f <- ok(e.nodes.createFile(c, "f.txt", blob(), actor(u)))
      _ <- ok(e.nodes.move(a, b, "A", actor(u)))
      f2 <- e.nodes.find(f.id).map(_.get)
      _ = assertEquals(f2.ancestors, List(root.id, b.id, a.id, c.id))
      b2 <- e.nodes.find(b.id).map(_.get)
      bad <- e.nodes.move(b2, c, "B", actor(u))
      _ = assert(bad.isLeft)
    } yield ()
  }

  withEnv("ごみ箱: 中身は見えなくなり、元の場所へ戻せる（同じ名前があれば別名）") { e =>
    for {
      u <- user(e, "ごみ箱")
      root <- e.nodes.root(u.id)
      dir <- ok(e.nodes.createFolder(root, "消す", actor(u)))
      f <- ok(e.nodes.createFile(dir, "f.txt", blob(), actor(u)))
      _ <- ok(e.nodes.trash(dir, actor(u)))
      gone <- e.nodes.find(f.id)
      _ = assertEquals(gone, None)
      list <- e.nodes.trashList(u.id)
      _ = assert(list.exists(t => t.id == dir.id && t.originalPath == "/"))
      _ <- ok(e.nodes.createFolder(root, "消す", actor(u)))
      back <- e.nodes.restore(dir, actor(u))
      _ = assertEquals(back.name, "消す (2)")
      f2 <- e.nodes.find(f.id)
      _ = assert(f2.isDefined)
    } yield ()
  }

  withEnv("上書きで版が残り、古い版・完全に削除した中身は blob_trash に積まれる") { e =>
    for {
      u <- user(e, "版")
      root <- e.nodes.root(u.id)
      f <- ok(e.nodes.createFile(root, s"v-${UUID.randomUUID()}.txt", blob(), actor(u)))
      f2 <- ok(e.nodes.replaceContent(f, blob(20), actor(u), keep = 1))
      f3 <- ok(e.nodes.replaceContent(f2, blob(30), actor(u), keep = 1))
      _ = assertEquals(f3.version, 3)
      vs <- e.nodes.versions(f.id)
      _ = assertEquals(vs.map(_._1.version), List(2)) // keep = 1
      stale <- e.nodes.replaceContent(f3, blob(), actor(u), keep = 1, expectedVersion = Some(2))
      _ = assert(stale.left.exists(_.status == 409))
      first <- sql"select count(*) from blob_trash where key = ${f.blobKey.get}".query[Int].unique.transact(e.xa)
      _ = assertEquals(first, 1)
      _ <- ok(e.nodes.trash(f3, actor(u)))
      _ <- e.nodes.purge(f3, actor(u))
      left <- sql"select count(*) from blob_trash where key = ${f3.blobKey.get} or key = ${f2.blobKey.get}".query[
        Int
      ].unique.transact(e.xa)
      _ = assertEquals(left, 2)
      any <- e.nodes.findAny(f.id)
      _ = assertEquals(any, None)
    } yield ()
  }

  withEnv("登録したアイコンは IdP のアイコンで上書きせず、差し替えた前の画像は後で消す") { e =>
    val sub = s"test:${UUID.randomUUID()}"
    for {
      u <- e.users.upsert(sub, "アイコン", None, Some("https://idp.example/a.png"))
      _ <- e.users.setAvatar(u.id, Some("avatars/k1"), Some("/api/users/x/avatar?v=1"))
      u2 <- e.users.upsert(sub, "アイコン", None, Some("https://idp.example/b.png"))
      _ = assertEquals(u2.avatarUrl, Some("/api/users/x/avatar?v=1"))
      _ <- e.users.setAvatar(u.id, Some("avatars/k2"), Some("/api/users/x/avatar?v=2"))
      _ <- e.users.setAvatar(u.id, None, None)
      key <- e.users.avatarKey(u.id)
      _ = assertEquals(key, None)
      gone <-
        sql"select count(*) from blob_trash where key in ('avatars/k1', 'avatars/k2')".query[Int].unique.transact(
          e.xa
        )
      _ = assertEquals(gone, 2)
      u3 <- e.users.upsert(sub, "アイコン", None, Some("https://idp.example/c.png"))
      _ = assertEquals(u3.avatarUrl, Some("https://idp.example/c.png"))
    } yield ()
  }

  withEnv("アイコンを sruru と連携しているあいだは IdP のアイコンを出し、OFF に戻すと登録したアイコンに戻る") { e =>
    val sub = s"test:${UUID.randomUUID()}"
    val local = (id: UUID) => s"/api/users/$id/avatar?v="
    def url(id: UUID) = e.users.find(id).map(_.flatMap(_.avatarUrl))
    (for {
      u <- e.users.upsert(sub, "連携", None, Some("https://idp.example/a.png"))
      _ <- e.users.setAvatar(u.id, Some("avatars/k1"), Some(s"${local(u.id)}1"))
      // ON: 登録したアイコンの人も IdP のアイコンにする（何度動かしても同じ）
      _ <- IO(IdpAvatar.set(true))
      _ <- e.users.applyAvatarSync(true)
      n <- e.users.applyAvatarSync(true)
      _ = assertEquals(n, 0)
      a <- url(u.id)
      _ = assertEquals(a, Some("https://idp.example/a.png"))
      // 連携中のログインは IdP の値を入れる
      u2 <- e.users.upsert(sub, "連携", None, Some("https://idp.example/b.png"))
      _ = assertEquals(u2.avatarUrl, Some("https://idp.example/b.png"))
      // 連携中に上げ直すと版を付け直す. 登録したアイコン（キー）はそのまま
      _ <- e.users.bustIdpAvatar(u.id, java.time.Instant.ofEpochSecond(42))
      b <- url(u.id)
      _ = assertEquals(b, Some("https://idp.example/b.png?v=42"))
      key <- e.users.avatarKey(u.id)
      _ = assertEquals(key, Some("avatars/k1"))
      // OFF: 登録したアイコンに戻す（何度動かしても同じ）
      _ <- IO(IdpAvatar.set(false))
      _ <- e.users.applyAvatarSync(false)
      m <- e.users.applyAvatarSync(false)
      _ = assertEquals(m, 0)
      c <- url(u.id)
      _ = assert(c.exists(_.startsWith(local(u.id))), c)
      // OFF のログインは登録したアイコンのまま. 外すと IdP のアイコンに戻る
      u3 <- e.users.upsert(sub, "連携", None, Some("https://idp.example/c.png"))
      _ = assertEquals(u3.avatarUrl, c)
      _ <- e.users.setAvatar(u.id, None, None)
      d <- url(u.id)
      _ = assertEquals(d, Some("https://idp.example/c.png"))
    } yield ()).guarantee(IO(IdpAvatar.set(false)))
  }

  withEnv("連携を ON にしても、IdP のアイコンの URL がまだ無い人は登録したアイコンのまま. 変更の知らせが来たら IdP のアイコンになる") { e =>
    val users = e.users
    val sub = s"test:${java.util.UUID.randomUUID()}"
    (for {
      u <- users.upsert(sub, "まだ", None, None)
      url = users.find(u.id).map(_.flatMap(_.avatarUrl))
      own = s"/api/users/${u.id}/avatar?v=1"
      _ <- users.setAvatar(u.id, Some("avatars/k1"), Some(own))
      _ <- IO(IdpAvatar.set(true))
      _ <- users.applyAvatarSync(true)
      // picture の無いログインでも消えない
      _ <- users.upsert(sub, "まだ", None, None)
      _ <- url.map(assertEquals(_, Some(own)))
      picture = Some("https://idp.example/a.png")
      _ <- users.updateFromIdp(sub, sbirds.auth.IdpProfile(None, None, None, picture, None))
      _ <- url.map(assertEquals(_, picture))
    } yield ()).guarantee(IO(IdpAvatar.set(false)))
  }

  withEnv("IdP の利用者を先に登録すると共有の候補に出て、ログインしたときに同じ利用者になる") { e =>
    val sub = s"test:${UUID.randomUUID()}"
    val name = s"先に登録${UUID.randomUUID().toString.take(8)}"
    for {
      me <- user(e, "共有する人")
      _ <- e.users.preRegister(sub, name, Some("pre@example.com"))
      _ <- e.users.preRegister(sub, "別の名前", None) // すでにあれば何もしない
      found <- e.users.sharees(name, me.id)
      _ = assertEquals(found.users.map(_.name), List(name))
      u <- e.users.upsert(sub, name, Some("pre@example.com"), None)
      _ = assertEquals(u.id, found.users.head.id)
    } yield ()
  }

  withEnv("所有者の違うフォルダへの移動: ごみ箱の中身は元の所有者に残り、共有は新しい所有者のものになる") { e =>
    for {
      a <- user(e, "渡す人")
      b <- user(e, "受け取る人")
      ra <- e.nodes.root(a.id)
      rb <- e.nodes.root(b.id)
      dir <- ok(e.nodes.createFolder(ra, "渡す", actor(a)))
      keep <- ok(e.nodes.createFile(dir, "k.txt", blob(), actor(a)))
      gone <- ok(e.nodes.createFile(dir, "t.txt", blob(), actor(a)))
      _ <- ok(e.nodes.trash(gone, actor(a)))
      shId <- ok(e.shares.create(
        dir.id,
        a.id,
        "link",
        None,
        None,
        "view",
        Some(UUID.randomUUID().toString),
        None,
        None,
        None
      ))
      _ <- ok(e.nodes.move(dir, rb, "渡す", actor(a)))
      k2 <- e.nodes.find(keep.id).map(_.get)
      _ = assertEquals(k2.ownerId, b.id)
      t2 <- e.nodes.trashed(a.id, gone.id)
      _ = assert(t2.exists(_.ancestors == List(ra.id))) // 元の所有者のルートの下へ外れる
      none <- e.nodes.trashed(b.id, gone.id)
      _ = assertEquals(none, None)
      sh2 <- e.shares.find(shId)
      _ = assertEquals(sh2.map(_.ownerId), Some(b.id))
    } yield ()
  }

  withEnv("容量には以前の版も数え、名前を変えると Content-Type も変わる") { e =>
    for {
      u <- user(e, "容量")
      root <- e.nodes.root(u.id)
      f <- ok(e.nodes.createFile(root, "a.html", blob(100), actor(u)))
      _ <- ok(e.nodes.replaceContent(f, blob(1), actor(u), keep = 5))
      used <- e.nodes.usage(u.id)
      _ = assertEquals(used, 101L)
      f2 <- e.nodes.find(f.id).map(_.get)
      r <- ok(e.nodes.rename(f2, "a.pdf", actor(u)))
      _ = assertEquals(r.contentType, Some("application/pdf"))
    } yield ()
  }

  withEnv("コピーはフォルダの中身ごと、新しい ID と祖先で作る") { e =>
    for {
      u <- user(e, "コピー")
      root <- e.nodes.root(u.id)
      a <- ok(e.nodes.createFolder(root, "元", actor(u)))
      s <- ok(e.nodes.createFolder(a, "中", actor(u)))
      _ <- ok(e.nodes.createFile(s, "x.txt", blob(), actor(u)))
      dest <- ok(e.nodes.createFolder(root, "先", actor(u)))
      c <- ok(e.nodes.copy(a, dest, "元", actor(u), k => IO.pure(k + "-copy")))
      sub <- e.nodes.subtree(c)
      _ = assertEquals(sub.map(_._2), List("中", "中/x.txt"))
      _ = assert(sub.forall((n, _) => n.ancestors.take(3) == List(root.id, dest.id, c.id)))
      _ = assert(sub.find(_._2 == "中/x.txt").flatMap(_._1.blobKey).exists(_.endsWith("-copy")))
    } yield ()
  }

  withEnv("名前の検索で % と _ は文字として扱う") { e =>
    for {
      u <- user(e, "検索")
      root <- e.nodes.root(u.id)
      tag = UUID.randomUUID().toString.take(6)
      _ <- ok(e.nodes.createFile(root, s"${tag}a_b.txt", blob(), actor(u)))
      _ <- ok(e.nodes.createFile(root, s"${tag}axb.txt", blob(), actor(u)))
      _ <- ok(e.nodes.createFile(root, s"${tag}100%.txt", blob(), actor(u)))
      hit1 <- e.nodes.search(Viewer(u.id, Nil), s"${tag}a_b", 10)
      _ = assertEquals(hit1.map(_._1.name), List(s"${tag}a_b.txt"))
      hit2 <- e.nodes.search(Viewer(u.id, Nil), "100%", 10)
      _ = assert(hit2.exists(_._1.name == s"${tag}100%.txt") && !hit2.exists(_._1.name.contains("axb")))
    } yield ()
  }

  withEnv("変更の配信: 小さい番号の変更が後からコミットされても、すき間から読み直して知らせる相手と組で返す") { e =>
    val activity = new ActivityStore(e.xa)
    def insertEvent(owner: UUID) =
      sql"""insert into file_event (node_id, owner_id, lineage, via, kind, name)
            values (${UUID.randomUUID()}, $owner, '{}'::uuid[], 'web', 'file.created', 'x') returning id"""
        .query[Long].unique
    for {
      a <- user(e, "持ち主")
      b <- user(e, "別の人")
      last <- activity.latestEvent
      // 別のノードのトランザクション: 番号は先に取るが、コミットは後（コミットを待たせる）
      gate <- Deferred[IO, Unit]
      lateId <- Deferred[IO, Long]
      late <- doobie.WeakAsync.liftK[IO, doobie.ConnectionIO].use(lift =>
        insertEvent(a.id).flatMap(id => lift(lateId.complete(id) *> gate.get).as(id)).transact(e.xa)
      ).start
      lid <- lateId.get
      _ <- insertEvent(b.id).transact(e.xa)
      evs1 <- activity.audienceAfter(last)
      (c1, fresh1) = GapCursor(last).advance(evs1.map(_._1), 0L)
      _ = assert(!fresh1.contains(lid))
      _ = assert(evs1.exists(_._2 == b.id))
      _ = assert(c1.pending.contains(lid), c1.pending)
      _ <- gate.complete(()) *> late.joinWithNever
      evs2 <- activity.audienceAfter(c1.last, c1.pending)
      (_, fresh2) = c1.advance(evs2.map(_._1), 1L)
      _ = assert(fresh2.contains(lid))
      _ = assert(evs2.contains((lid, a.id)))
      _ <- activity.notify(List(a.id), "share", "t", "", None, None)
      _ <- activity.notifiedWithin(scala.concurrent.duration.Duration(1, "minute")).map(ns =>
        assert(ns.exists(_._2 == a.id))
      )
    } yield ()
  }

  withEnv("公開リンクは期限が切れると引けない。存在しない相手への共有は ShareTargetNotFound") { e =>
    for {
      a <- user(e, "所有者")
      root <- e.nodes.root(a.id)
      dir <- ok(e.nodes.createFolder(root, "公開", actor(a)))
      t1 = UUID.randomUUID().toString
      t2 = UUID.randomUUID().toString
      live <- ok(e.shares.create(dir.id, a.id, "link", None, None, "view", Some(t1), None, None, None))
      old <- ok(e.shares.create(
        dir.id,
        a.id,
        "link",
        None,
        None,
        "view",
        Some(t2),
        None,
        Some(java.time.LocalDate.now().minusDays(2)),
        None
      ))
      _ <- e.shares.byToken(t1).map(r => assertEquals(r.map(_.id), Some(live)))
      _ <- e.shares.byToken(t2).map(r => assertEquals(r, None))
      _ <- e.shares.findActive(old).map(r => assertEquals(r, None))
      _ <- e.shares.findActive(live).map(r => assertEquals(r.map(_.id), Some(live)))
      missing <- e.shares.create(dir.id, a.id, "user", Some(UUID.randomUUID()), None, "view", None, None, None, None)
      _ = assertEquals(missing.left.map(_.code), Left(ErrorCode.ShareTargetNotFound))
    } yield ()
  }

  withEnv("ごみ箱の起点（中に入れ子で捨てたものは除く）・まとめて取る・子孫") { e =>
    for {
      u <- user(e, "所有者")
      root <- e.nodes.root(u.id)
      dir <- ok(e.nodes.createFolder(root, "親", actor(u)))
      sub <- ok(e.nodes.createFolder(dir, "子", actor(u)))
      f <- ok(e.nodes.createFile(sub, "a.txt", blob(), actor(u)))
      g <- ok(e.nodes.createFile(root, "b.txt", blob(), actor(u)))
      _ <- e.nodes.subtree(dir).map(t => assertEquals(t.map(_._2), List("子", "子/a.txt")))
      _ <- e.nodes.findMany(List(g.id, f.id, g.id, UUID.randomUUID())).map(ns =>
        assertEquals(ns.map(_.id), List(g.id, f.id))
      )
      _ <- ok(e.nodes.trash(sub, actor(u)))
      _ <- ok(e.nodes.trash(dir, actor(u)))
      _ <- ok(e.nodes.trash(g, actor(u)))
      roots <- e.nodes.trashRoots(u.id)
      _ = assertEquals(roots.map(_.id).toSet, Set(dir.id, g.id))
      _ <- roots.traverse_(e.nodes.purge(_, actor(u)))
      _ <- e.nodes.trashList(u.id).map(l => assertEquals(l, Nil))
    } yield ()
  }

  withEnv("有効期限を過ぎたファイルはごみ箱へ移り、期限は外れる（延ばしたものは移らない）") { e =>
    for {
      u <- user(e, "期限")
      root <- e.nodes.root(u.id)
      dir <- ok(e.nodes.createFolder(root, s"期限-${UUID.randomUUID()}", actor(u)))
      old <- ok(e.nodes.createFile(dir, "old.txt", blob(), actor(u)))
      keep <- ok(e.nodes.createFile(dir, "keep.txt", blob(), actor(u)))
      past = java.time.Instant.now().minusSeconds(60)
      future = java.time.Instant.now().plusSeconds(3600)
      o2 <- e.nodes.setExpiry(old, Some(past))
      _ = assertEquals(o2.expiresAt.map(_.getEpochSecond), Some(past.getEpochSecond))
      _ <- e.nodes.setExpiry(keep, Some(future))
      expired <- e.nodes.expiredFiles(10000).map(_.map(_.id).toSet)
      _ = assert(expired.contains(old.id))
      _ = assert(!expired.contains(keep.id))
      // 期限を延ばしてから expire が呼ばれても移さない
      _ <- e.nodes.setExpiry(keep, Some(past))
      _ <- e.nodes.setExpiry(keep, Some(future))
      _ <- e.nodes.expire(keep)
      _ <- e.nodes.expire(old)
      alive <- e.nodes.children(Viewer(u.id, Nil), dir.id).map(_.map(_.name))
      _ = assertEquals(alive, List("keep.txt"))
      trashed <- e.nodes.trashed(u.id, old.id)
      _ = assertEquals(trashed.flatMap(_.expiresAt), None)
      after <- e.nodes.expiredFiles(10000).map(_.map(_.id).toSet)
      _ = assert(!after.contains(old.id))
    } yield ()
  }

}

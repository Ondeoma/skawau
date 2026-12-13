package skawau.api

import cats.effect.*
import doobie.Transactor
import sbirds.db.JobLock
import sbirds.http.SecretRewrap
import skawau.auth.SecretBox

/** DB に暗号化して持つ秘密の値（APP_SECRET の鍵. 文脈は `表.列:id`）を、今の鍵の v2 にそろえる. */
object Secrets {

  /** 前の版の平文の公開リンクのトークン（引くためのハッシュと、表示し直すための暗号文に移して null にする）. */
  val plains: List[SecretRewrap.Plain] = List(
    SecretRewrap.Plain("share", "token", "token_enc", hash = Some("token_hash"), where = Some("kind = 'link'"))
  )

  /**
   * 起動のときに裏で 1 回動かす（JobLock で 1 台だけ）. 前の版の平文の公開リンクのトークンをハッシュと暗号文に移してから、
   * 前の鍵（APP_SECRET_PREVIOUS）の暗号文を書き直す. 何度動かしても同じ.
   */
  def migrate(xa: Transactor[IO], lock: JobLock, box: SecretBox): IO[Unit] =
    SecretRewrap.run(xa, lock, box)(Nil, plains)
}

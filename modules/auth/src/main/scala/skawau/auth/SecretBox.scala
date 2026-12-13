package skawau.auth

/** skawau の秘密の値の暗号化（鍵の salt は skawau 固有. 変えると保存済みの値を復号できなくなる）. */
object SecretBox {

  /** previous は前の APP_SECRET（APP_SECRET_PREVIOUS. 入れ替えのときだけ. 読むときだけ使う）. */
  def apply(secret: String, previous: List[String] = Nil): sbirds.auth.SecretBox =
    new sbirds.auth.SecretBox(secret, "skawau-secret-box:", previous)
}

type SecretBox = sbirds.auth.SecretBox

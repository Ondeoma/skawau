package skawau.auth

import io.circe.Json
import io.circe.syntax.*

/**
 * APP_SECRET で署名する値（公開リンクの Cookie・Document Server に渡す URL）。用途（use）を署名に入れて確かめ、
 * ほかの用途の署名を取り違えて受け付けないようにする。
 */
object Signed {

  /** 公開リンクの Cookie（パスワードを確かめたあと）。 */
  val Link = "link"

  /** Document Server が文書を取る URL。 */
  val Download = "dl"

  /** Document Server の保存の知らせの URL。 */
  val Callback = "cb"

  def sign(use: String, secret: String)(fields: (String, Json)*): String =
    Jwt.sign(Json.obj(("use" -> use.asJson) +: fields*), secret)

  /** 署名・期限・用途を確かめてペイロードを返す。 */
  def verify(token: String, secret: String, use: String): Either[String, Json] =
    Jwt.verify(token, secret).flatMap(j => Either.cond(j.hcursor.get[String]("use").contains(use), j, "用途が違います"))
}

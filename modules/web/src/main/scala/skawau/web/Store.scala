package skawau.web

import io.github.ondeoma.scalactive.components.ComponentManager.*
import skawau.shared.*

import java.util.UUID
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue

/** プレビューで開いているファイル（同じフォルダの中で前後に送れる）. token は公開リンクで開いたとき. */
final case class PreviewReq(items: List[NodeDto], index: Int, token: Option[String] = None) {
  def current: NodeDto = items(index)
}

/** 移動・コピーのダイアログ. */
final case class MoveReqUi(items: List[NodeDto], copy: Boolean, from: Option[UUID])

/** 画面全体で共有する状態と、変更の自動同期（SSE で知らせを受けて表示を取り直す. つながらないときは15秒ごと）. */
object Store {

  val me: RV[Option[MeDto]] = RV(None)
  val config: RV[Option[ClientConfigDto]] = RV(None)
  val unread: RV[UnreadDto] = RV(UnreadDto(0))

  /** ファイルに変更があるたびに増える. 各画面はこれを監視して表示を取り直す. */
  val tick: RV[Int] = RV(0)

  /** 画面の上に重ねるダイアログ（App.st が描く）. */
  val shareFor: RV[Option[NodeDto]] = RV(None)
  val expiryFor: RV[Option[NodeDto]] = RV(None)
  val moveReq: RV[Option[MoveReqUi]] = RV(None)
  val preview: RV[Option[PreviewReq]] = RV(None)

  /** 左のメニュー（狭い画面で開閉する）. */
  val sideOpen: RV[Boolean] = RV(false)

  def myId: Option[UUID] = me.v.map(_.id)
  def isAdmin = me.mapC(_.exists(_.isAdmin))

  /** 外部の人（共有されたものだけを使う. 自分のルート・共有したもの・容量は出さない） */
  def isGuest = me.mapC(_.exists(_.isGuest))
  def notGuest = isGuest.mapC(!_)
  def office: Option[OfficeInfoDto] = config.v.flatMap(_.office)

  /** 自分の情報（容量の使用量を含む）を読み直す. */
  /** 自分（アイコンの表示用. 画面の部品の中で呼ぶこと）. */
  def mePerson = me.mapC(_.map(m => Person(m.id.toString, m.name, m.avatarUrl)))

  def reloadMe(): Unit = Api.me().foreach(m => me := Some(m))

  // ---------------------------------------------------------------- 自動同期（SSE）

  private val live = new sbirds.web.LiveStream(
    () => Option.when(me.v.isDefined)("/api/stream"),
    () => refresh()
  )

  /** 表示中の一覧・通知の件数・容量を取り直す. */
  def refresh(): Unit = if (me.v.isDefined) {
    tick := tick.v + 1
    Api.unread().foreach { u => if (u != unread.v) unread := u; sbirds.web.Badge.set(u.unread) }
    reloadMe()
  }

  /** 自分の操作の直後. */
  def changed(): Unit = live.soon()

  def connect(): Unit = live.connect()

  def startSync(): Unit = live.start()

}

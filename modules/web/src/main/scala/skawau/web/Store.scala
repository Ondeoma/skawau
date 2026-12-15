package skawau.web

import io.github.ondeoma.scalactive.components.ComponentManager.*
import org.scalajs.dom
import skawau.shared.*

import java.util.UUID
import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js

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

  private var stream: Option[dom.EventSource] = None
  private var pending: Option[Int] = None
  private var lastSync = 0.0

  /** 知らせが続けて届いてもまとめて1回だけ取り直す. */
  private def soon(): Unit =
    if (pending.isEmpty) pending = Some(dom.window.setTimeout(() => { pending = None; refresh() }, 300))

  private def live: Boolean = stream.exists(_.readyState == dom.EventSource.OPEN)

  /** 表示中の一覧・通知の件数・容量を取り直す. */
  def refresh(): Unit = if (me.v.isDefined) {
    lastSync = js.Date.now()
    tick := tick.v + 1
    Api.unread().foreach { u => if (u != unread.v) unread := u; sbirds.web.Badge.set(u.unread) }
    reloadMe()
  }

  /** 自分の操作の直後. */
  def changed(): Unit = soon()

  def connect(): Unit = if (me.v.isDefined && stream.isEmpty) {
    val es = new dom.EventSource("/api/stream")
    es.addEventListener("change", (_: dom.MessageEvent) => soon())
    es.addEventListener("notify", (_: dom.MessageEvent) => soon())
    // つなぎ直したとき（ノードの切り替わりなど）は、切れていた間の変更を取り直す
    es.addEventListener("open", (_: dom.Event) => soon())
    stream = Some(es)
  }

  def startSync(): Unit = {
    // SSE でつながっている間は、念のため60秒ごとにだけ確認する
    dom.window.setInterval(
      () => {
        // サーバーに断られて（503・429 など）ブラウザがつなぎ直すのをやめた SSE は、作り直す
        if (stream.exists(_.readyState == dom.EventSource.CLOSED)) { stream = None; connect() }
        if (dom.document.visibilityState.toString == "visible" && (!live || js.Date.now() - lastSync > 60000))
          refresh()
      },
      15000
    )
    dom.document.addEventListener(
      "visibilitychange",
      (_: dom.Event) => if (dom.document.visibilityState.toString == "visible") refresh()
    )
  }

}

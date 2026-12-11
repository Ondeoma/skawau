<script lang="scala">
import skawau.web.*
import skawau.shared.*

import scala.scalajs.concurrent.JSExecutionContext.Implicits.queue
import scala.scalajs.js

// 有効期限のダイアログ（Store.expiryFor のファイル）: 日時を選んで設定する. 過ぎると自動でごみ箱へ移る.
case class State(value: RV[String])

def node: Option[NodeDto] = Store.expiryFor.v

/** 今の期限（なければ明日の今ごろ）を入れておく. */
def initState() = State(RV(node.flatMap(_.expiresAt).map(Fmt.localInput).getOrElse(after(24 * 60))))

/** 今から minutes 分後（分の単位にそろえる）の datetime-local の値. */
def after(minutes: Int): String = {
  val d = new js.Date(js.Date.now() + minutes * 60000.0)
  d.setSeconds(0, 0)
  Fmt.localInputOf(d)
}

def close(): Unit = Store.expiryFor := None

def save(s: State): Unit = node.foreach { n =>
  Fmt.fromLocalInput(s.value.v) match {
    case None => Toasts.show("日時を選んでください")
    case Some(at) =>
      Toasts.report(Api.setExpiry(n.id, Some(at))) { r =>
        Toasts.show(r.expiresAt.fold("有効期限を外しました")(t => s"有効期限を ${Fmt.dateTime(t)} にしました"))
        close()
        Store.changed()
      }
  }
}

def clear(): Unit = node.foreach { n =>
  Toasts.report(Api.setExpiry(n.id, None)) { _ => Toasts.show("有効期限を外しました"); close(); Store.changed() }
}

def title = Store.expiryFor.mapC(_.map(n => s"「${n.name}」の有効期限").getOrElse(""))
def hasExpiry = Store.expiryFor.mapC(_.exists(_.expiresAt.isDefined))
def current = Store.expiryFor.mapC(_.flatMap(_.expiresAt).fold("なし")(t => Fmt.dateTime(t)))
def minValue: String = after(1)
</script>

<template>
  <Modal :onClose="_ => close()">
    <h2>{{ title }}</h2>
    <p class="muted small">選んだ日時を過ぎると、自動でごみ箱へ移ります（ごみ箱からは元に戻せます）。今の有効期限: {{ current }}</p>
    <div class="row when">
      <span>日時</span>
      <input type="datetime-local" :min="minValue" :value="s.value" @input="s.value := Dom.value(event)">
    </div>
    <div class="row quick">
      <button class="small" @click="s.value := after(60)">1時間後</button>
      <button class="small" @click="s.value := after(24 * 60)">1日後</button>
      <button class="small" @click="s.value := after(7 * 24 * 60)">7日後</button>
      <button class="small" @click="s.value := after(30 * 24 * 60)">30日後</button>
    </div>
    <div class="actions">
      <button v-if="hasExpiry" class="danger" @click="clear()">期限を外す</button>
      <button @click="close()">キャンセル</button>
      <button class="primary" @click="save(s)">設定する</button>
    </div>
  </Modal>
</template>

<style scoped>
.when { gap: .6rem; margin: .8rem 0 .4rem; }
.quick { gap: .4rem; flex-wrap: wrap; }
</style>

package skawau.api

import cats.effect.*
import cats.syntax.all.*
import fs2.Stream
import sbirds.db.FeedLoop
import sbirds.http.FeedHub
import sbirds.observe.Log
import skawau.core.ErrorCode
import skawau.db.*

import java.util.UUID
import scala.concurrent.duration.*

/** 変更の配信（SSE）。1秒ごとに新しい変更履歴と通知を DB で確かめ（FeedLoop）、関係する人（所有者・共有の相手）の画面へ知らせる（FeedHub）。 */
final class EventFeed(activity: ActivityStore, hub: FeedHub[FeedItem]) {

  def loop: IO[Nothing] =
    FeedLoop.run(1.second, activity.latestEvent, activity.audienceAfter, _._1, activity.notifiedWithin)(
      _.groupMapReduce(_._2)(_._1)(math.max).toList.traverse_((k, id) => hub.publishTo(k, FeedItem.Changed(k, id))),
      _.traverse_(u => hub.publishTo(u, FeedItem.Notified(u))),
      e => Log.report(ErrorCode.EventFeedFailed, e.toString, e)
    )

  /** 購読する。接続が多すぎれば None。 */
  def subscribe(user: UUID): IO[Option[Stream[IO, FeedItem]]] = hub.subscribe(user)
}

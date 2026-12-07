package skawau.api

import cats.effect.*
import cats.syntax.all.*
import fs2.Stream
import fs2.concurrent.Topic
import sbirds.db.{GapCursor, SeenWindow}
import skawau.core.ErrorCode
import skawau.db.*

import java.util.UUID
import scala.concurrent.duration.*

/**
 * 変更の配信（SSE）。各ノードが1秒ごとに新しい変更履歴と通知を DB で確かめ、関係する人（所有者・共有の相手）の画面へ知らせる
 * （ノードどうしの連絡は不要。DB がどのノードの変更も持っているため）。
 * 別のノードの書き込みが番号の順にコミットされるとは限らないので、変更履歴は読み位置（GapCursor）のすき間も読み直し、
 * 通知は直近の NotifyWindow の間のものを読み直して、初めてのものだけを配る（取りこぼさない）。
 */
final class EventFeed(activity: ActivityStore, topic: Topic[IO, FeedItem]) {

  /** 通知を読み直す窓（これより長くかかったトランザクションの通知は、画面の定期の読み直しで追いつく）。 */
  private val NotifyWindow = 60.seconds

  def loop: IO[Nothing] =
    activity.latestEvent.flatMap { start =>
      def step(cursor: GapCursor, notified: SeenWindow[UUID]): IO[(GapCursor, SeenWindow[UUID])] =
        for {
          evs <- activity.audienceAfter(cursor.last, cursor.pending)
          now <- IO.realTime.map(_.toMillis)
          (nextCursor, fresh) = cursor.advance(evs.map(_._1), now)
          _ <- evs.filter(e => fresh.contains(e._1)).groupMapReduce(_._2)(_._1)(math.max).toList.traverse_((u, id) =>
            topic.publish1(FeedItem.Changed(u, id))
          )
          ns <- activity.notifiedWithin(NotifyWindow)
          (nextNotified, freshNs) = notified.advance(ns.map(_._1), now)
          _ <- ns.filter(n => freshNs.contains(n._1)).map(_._2).distinct.traverse_(u =>
            topic.publish1(FeedItem.Notified(u))
          )
        } yield (nextCursor, nextNotified)
      def go(cursor: GapCursor, notified: SeenWindow[UUID]): IO[Nothing] =
        IO.sleep(1.second) *> step(cursor, notified).handleErrorWith(e =>
          sbirds.observe.Log.report(ErrorCode.EventFeedFailed, e.toString, e).as((cursor, notified))
        )
          .flatMap((c, n) => go(c, n))
      // 起動前の通知は配らない（窓の中にあるものを配り済みにしておく）
      (activity.notifiedWithin(NotifyWindow), IO.realTime.map(_.toMillis)).flatMapN((ns, now) =>
        go(GapCursor(start), SeenWindow[UUID](NotifyWindow.toMillis).advance(ns.map(_._1), now)._1)
      )
    }

  def subscribe: Stream[IO, FeedItem] = topic.subscribe(256)
}

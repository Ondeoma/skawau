package skawau.db

import sbirds.db.*
import sbirds.shared.AppError
import skawau.core.ErrorCode
import cats.effect.*
import cats.syntax.all.*
import doobie.*
import doobie.implicits.*
import doobie.postgres.implicits.*
import sbirds.auth.SecretBox
import skawau.shared.*

import java.time.{Instant, LocalDate}
import java.util.UUID

/** 共有の行（token は公開リンクのトークンを開いた値. 開けなければ None）。 */
final case class ShareRow(id: UUID,
                          nodeId: UUID,
                          ownerId: UUID,
                          kind: String,
                          userId: Option[UUID],
                          groupId: Option[UUID],
                          permission: String,
                          token: Option[String],
                          passwordHash: Option[String],
                          expiresAt: Option[LocalDate],
                          label: Option[String],
                          createdAt: Instant)

/**
 * 共有（ユーザー・グループ・公開リンク）。
 * 公開リンクのトークンは、引くためのハッシュ（token_hash）と、表示し直すための暗号文（token_enc. 文脈は `share.token_enc:id`）で持つ。
 * 前の版の平文の列（token）は、起動のときに SecretRewrap（skawau.api.Secrets）で移して空にする（それまでは平文の値を使う）。
 */
final class ShareStore(xa: Transactor[IO], box: SecretBox) extends TxStore(xa) {

  private final case class ShareRaw(id: UUID,
                                    nodeId: UUID,
                                    ownerId: UUID,
                                    kind: String,
                                    userId: Option[UUID],
                                    groupId: Option[UUID],
                                    permission: String,
                                    tokenEnc: Option[String],
                                    token: Option[String],
                                    passwordHash: Option[String],
                                    expiresAt: Option[LocalDate],
                                    label: Option[String],
                                    createdAt: Instant) {
    def row: ShareRow = ShareRow(
      id,
      nodeId,
      ownerId,
      kind,
      userId,
      groupId,
      permission,
      box.reveal(tokenEnc, token, ShareStore.context(id)),
      passwordHash,
      expiresAt,
      label,
      createdAt
    )
  }

  private val cols =
    fr"""s.id, s.node_id, s.owner_id, s.kind, s.user_id, s.group_id, s.permission, s.token_enc, s.token, s.password_hash, s.expires_at,
         s.label, s.created_at"""

  private val dtoSelect =
    fr"select" ++ cols ++
      fr""", u.id, u.name, u.avatar_url, g.id, g.name, (select count(*)::int from group_member m where m.group_id = g.id),
          o.id, o.name, o.avatar_url
          from share s join app_user o on o.id = s.owner_id left join app_user u on u.id = s.user_id left join user_group g on g.id = s.group_id"""

  private def toDto(base: String)(r: (ShareRow, Option[UserBrief], Option[GroupBrief], UserBrief)): ShareDto = {
    val (s, u, g, o) = r
    ShareDto(
      s.id,
      s.nodeId,
      s.kind,
      u,
      g,
      s.permission,
      s.token,
      s.token.map(t => s"$base/s/$t"),
      s.token.filter(_ => s.permission != Perm.Upload).map(t => s"$base/d/$t"),
      s.passwordHash.isDefined,
      s.expiresAt.map(_.toString),
      s.label,
      s.createdAt,
      o
    )
  }

  private def one(where: Fragment): IO[Option[ShareRow]] =
    tx((fr"select" ++ cols ++ fr"from share s where" ++ where).query[ShareRaw].option).map(_.map(_.row))

  def find(id: UUID): IO[Option[ShareRow]] = one(fr"s.id = $id")

  /**
   * 有効な（期限の切れていない）公開リンクの共有。期限は DB の日付で判定する（ユーザーへの共有の判定と同じ時計にする）。
   * トークンのハッシュで引く（前の版の平文の列が残っていれば、それでも引く）。
   */
  def byToken(token: String): IO[Option[ShareRow]] =
    one(fr"s.kind = 'link' and (s.token_hash = ${SecretBox.hash(token)} or s.token = $token) and" ++ unexpired)
      .map(_.map(_.copy(token = Some(token))))

  /** 有効な（期限の切れていない）共有。 */
  def findActive(id: UUID): IO[Option[ShareRow]] = one(fr"s.id = $id and" ++ unexpired)

  private val unexpired = fr"(s.expires_at is null or s.expires_at >= current_date)"

  def dto(id: UUID, base: String): IO[Option[ShareDto]] =
    tx((dtoSelect ++ fr"where s.id = $id").query[(ShareRaw, Option[UserBrief], Option[GroupBrief], UserBrief)].option)
      .map(_.map(r => toDto(base)(r.copy(_1 = r._1.row))))

  /** ノードに付いている共有（祖先のものは含まない）。 */
  def forNode(nodeId: UUID, base: String): IO[List[ShareDto]] =
    tx((dtoSelect ++ fr"where s.node_id = $nodeId order by s.kind desc, s.created_at")
      .query[(ShareRaw, Option[UserBrief], Option[GroupBrief], UserBrief)].to[List]).map(_.map(r =>
      toDto(base)(r.copy(_1 = r._1.row))
    ))

  /** 自分が所有するファイルに付いている共有。 */
  def byOwner(ownerId: UUID, base: String): IO[List[ShareDto]] =
    tx((dtoSelect ++
      fr"join node n on n.id = s.node_id where n.owner_id = $ownerId and n.deleted_at is null order by s.created_at desc")
      .query[(ShareRaw, Option[UserBrief], Option[GroupBrief], UserBrief)].to[List]).map(_.map(r =>
      toDto(base)(r.copy(_1 = r._1.row))
    ))

  def create(nodeId: UUID,
             ownerId: UUID,
             kind: String,
             userId: Option[UUID],
             groupId: Option[UUID],
             permission: String,
             token: Option[String],
             passwordHash: Option[String],
             expires: Option[LocalDate],
             label: Option[String]): IO[Either[AppError, UUID]] = {
    val id = UUID.randomUUID()
    val (hash, enc) = tokenCols(id, token)
    tx(
      sql"""insert into share (id, node_id, owner_id, kind, user_id, group_id, permission, token_hash, token_enc, password_hash,
              expires_at, label)
             values ($id, $nodeId, $ownerId, $kind, $userId, $groupId, $permission, $hash, $enc, $passwordHash, $expires,
                     $label)""".update.run
    )
      .as(Right(id): Either[AppError, UUID])
      .recover {
        case e: java.sql.SQLException if e.getSQLState == "23505" => Left(AppError(ErrorCode.AlreadySharedWith))
        // 相手（ユーザー・グループ）がいない（外部キーの違反）
        case e: java.sql.SQLException if e.getSQLState == "23503" => Left(AppError(ErrorCode.ShareTargetNotFound))
      }
  }

  /** password・expires は Some(None) で外す。 */
  def update(id: UUID,
             permission: Option[String],
             passwordHash: Option[Option[String]],
             expires: Option[Option[LocalDate]],
             label: Option[Option[String]]): IO[Unit] = {
    val sets = List(
      permission.map(v => fr"permission = $v"),
      passwordHash.map(v => fr"password_hash = $v"),
      expires.map(v => fr"expires_at = $v"),
      label.map(v => fr"label = $v")
    ).flatten
    if sets.isEmpty then IO.unit else tx((fr"update share" ++ Sql.set(sets) ++ fr"where id = $id").update.run.void)
  }

  def delete(id: UUID): IO[Unit] = tx(sql"delete from share where id = $id".update.run.void)

  /** 公開リンクのトークンのハッシュと暗号文. */
  private def tokenCols(id: UUID, token: Option[String]): (Option[String], Option[String]) =
    (token.map(SecretBox.hash), token.map(box.encrypt(_, ShareStore.context(id))))

  /** 共有の相手（グループはその所属者。所有者は除く）。通知に使う。 */
  def recipients(s: ShareRow): IO[List[UUID]] = tx(
    (s.userId, s.groupId) match {
      case (Some(u), _) => List(u).filterNot(_ == s.ownerId).pure[ConnectionIO]
      case (_, Some(g)) =>
        sql"select user_id from group_member where group_id = $g and user_id <> ${s.ownerId}".query[UUID].to[List]
      case _ => List.empty[UUID].pure[ConnectionIO]
    }
  )
}

object ShareStore {

  /** 公開リンクのトークンの暗号文の文脈. */
  def context(id: UUID): String = SecretBox.context("share", "token_enc", id)
}

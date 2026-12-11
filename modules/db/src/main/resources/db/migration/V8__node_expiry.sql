-- ファイルの有効期限。過ぎたものは定期処理がごみ箱へ移す（ごみ箱からは TRASH_DAYS の間、元に戻せる）
alter table node add column expires_at timestamptz;
create index node_expires_idx on node (expires_at) where expires_at is not null and deleted_at is null;

-- 公開リンクのトークンを平文で持たない。引くためのハッシュ（sha256 の 16 進）と、画面に表示し直すための暗号文（APP_SECRET の鍵. lib の SecretBox の v2）を持つ。
-- 平文の列の値は、ここでは移さない（APP_SECRET は DB から分からないため）。起動のときにコードで token_hash・token_enc に入れ、token を空にする。
-- token は、移し終えたことを確かめてから次の版で消す。
alter table share
  add column token_hash text unique,
  add column token_enc  text;

-- 公開リンクには、平文かハッシュのどちらかのトークンがある（前の版の check を置き換える）
do $$
declare
  c text;
begin
  select conname into c from pg_constraint
   where conrelid = 'share'::regclass and contype = 'c' and pg_get_constraintdef(oid) like '%token IS NOT NULL%';
  execute format('alter table share drop constraint %I', c);
end $$;
alter table share add constraint share_link_token check ((kind = 'link') = (token is not null or token_hash is not null));

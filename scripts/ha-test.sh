#!/usr/bin/env bash
# 複数台の構成（scripts/ha-up.sh）の試験: ノードを止めながら、ファイルのアップロード（中身は S3）と、
# 別のノードからのダウンロードで中身が一致するかを確かめる（流れは lib.sh の ha_check）
set -euo pipefail
cd "$(dirname "$0")/.."
source scripts/lib.sh
WORK=$(mktemp -d)
trap 'rm -rf "$WORK"' EXIT
ha_prepare() {
  local root; root=$(ha_api GET /api/files/root | ha_json "d['folder']['id']")
  DIR=$(ha_api POST "/api/files/$root/folders" "{\"name\":\"HA 試験 $(date +%s)\"}" | ha_json "d['id']")
}
# 本文をそのまま PUT でアップロードする（ha_api と同じく Origin と X-Skawau を付ける）. 中身は ID ごとに $WORK に控える
ha_create() {
  local f="$WORK/up" id
  printf 'HA 試験の中身: %s %s\n' "$1" "$RANDOM$RANDOM" > "$f"
  id=$(curl -sf -b "$HA_COOKIE" -H "Origin: $HA_BASE" -H "X-Skawau: 1" -T "$f" \
    "$HA_BASE/api/files/$DIR/upload?name=$(python3 -c 'import sys,urllib.parse; print(urllib.parse.quote(sys.argv[1]))' "$1.txt")" | ha_json "d['id']")
  mv "$f" "$WORK/$id"
  echo "$id"
}
# ラウンドロビンで次のノードに当たる. 中身が控えと一致すれば成功
ha_read() { ha_api GET "/api/files/$1/content" | cmp -s - "$WORK/$1"; }
ha_count() { ha_api GET "/api/files/$DIR/children" | ha_json "len(d['items'])"; }
ha_check

#!/bin/bash
# 部署前看素材同步会让哪些目录的版本变（#1595）。
#
# 服务端按「文件名 + 大小 + 修改时刻」给每个素材目录算版本（AssetVersion.scala），目录里任一文件被同步（内容或修改时刻变了）
# 或删掉，部署后这个目录的版本就变，所有玩家浏览器里缓存的整个目录作废、要重下。12-03 一次管线重跑改了 3894 个文件的
# 修改时刻（约 230MB），部署后 5Mbps 出网顶满十几分钟、选人页黑屏。
#
#   deploy/jvm/asset-diff.sh      列出版本会变的目录和大小；合计超过上限退出码 3（deploy.sh 据此停下）
# 环境变量：
#   MIR_ASSETS_LIMIT_MB   上限（默认 20，按会作废的目录整个算）
#   MIR_ASSETS_OK=1       确认过这些目录确实要让玩家重下（如新加了地图、换了图）：只列出、不拦
#   MIR_DEPLOY_HOST       ssh 目标（默认 mir）
# 只读：rsync 只做 --dry-run。服务器上还没有素材目录（第一次部署）时不拦；ssh 连不上退出码 4。
set -euo pipefail
cd "$(dirname "$0")/../.."
H=${MIR_DEPLOY_HOST:-mir}
LIMIT_MB=${MIR_ASSETS_LIMIT_MB:-20}
DST=/opt/mir176/public/assets

# ssh 自身失败（连不上、证书过期、ssh 配置坏了）退出码是 255，只有远端 test 返回 1 才是真没有这个目录；
# 别把连不上当成「第一次部署」放行（12-14 19:10 ~/.ssh/config 坏了时就被放行过，#1974）
rc=0
ssh -o ConnectTimeout=15 "${H}" "test -d ${DST}" || rc=$?
case ${rc} in
  0) ;;
  1) echo "== 素材：服务器上还没有 ${DST}，第一次全量同步"; exit 0 ;;
  *) echo "== 素材：连不上 ${H}（ssh 退出码 ${rc}），没法比对素材；先查 ssh（ssh -G ${H} 看 hostname 对不对、证书过没过期）" >&2; exit 4 ;;
esac

# 和 deploy.sh 同步素材那行同样的参数，只加 --dry-run；%i 是变化种类（<f 要传到远端的文件（本机同步时是 >f）、*deleting 要删的、cd+++ 新目录）
changes=$(rsync -az --delete --dry-run --out-format='%i %n' public/assets/ "${H}:${DST}/")

# 新建的目录：里面的文件玩家从没缓存过，不算作废
new_dirs=$(awk '$1 ~ /^cd\+/ { sub(/\/$/, "", $2); print $2 }' <<<"${changes}")
# 有文件要传或要删的目录（根上的文件算 "."）
touched=$(awk '$1 ~ /^[<>]f/ || $1 == "*deleting" { n = $2; if (n ~ /\/$/) next; d = n; if (sub(/\/[^\/]*$/, "", d) == 0) d = "."; print d }' <<<"${changes}" | sort -u)

total_kb=0
stale=()
new_kb=0
while IFS= read -r d; do
  [[ -z ${d} ]] && continue
  kb=$(du -sk "public/assets/${d}" 2>/dev/null | awk '{print $1}')
  kb=${kb:-0}
  if grep -qxF "${d}" <<<"${new_dirs}"; then
    new_kb=$(( new_kb + kb ))
  else
    n=$(awk -v d="${d}" '($1 ~ /^[<>]f/ || $1 == "*deleting") { x = $2; if (sub(/\/[^\/]*$/, "", x) == 0) x = "."; if (x == d) c++ } END { print c + 0 }' <<<"${changes}")
    stale+=("${d}	$(( kb / 1024 ))MB	${n} 个文件变")
    total_kb=$(( total_kb + kb ))
  fi
done <<<"${touched}"

if (( ${#stale[@]} == 0 )); then
  echo "== 素材：已有目录的版本都不变（新目录 $(( new_kb / 1024 ))MB，玩家去到才下）"
  exit 0
fi
echo "== 素材：${#stale[@]} 个已有目录的版本会变，玩家缓存作废、共约 $(( total_kb / 1024 ))MB 要重下（新目录另有 $(( new_kb / 1024 ))MB）："
printf '   %s\n' "${stale[@]}" | sort -t$'\t' -k2 -rn | head -40 | column -t -s$'\t'
(( ${#stale[@]} > 40 )) && echo "   …（共 ${#stale[@]} 个）"
if (( total_kb > LIMIT_MB * 1024 )); then
  if [[ ${MIR_ASSETS_OK:-} == 1 ]]; then
    echo "== 超过 ${LIMIT_MB}MB，MIR_ASSETS_OK=1 已确认，照常同步"
  else
    echo "== 超过 ${LIMIT_MB}MB：确认要让玩家重下这些目录就加 MIR_ASSETS_OK=1 重跑；不是有意改的素材（如重跑管线只改了修改时刻），先在本机查清再部署"
    exit 3
  fi
fi

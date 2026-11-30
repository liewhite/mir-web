#!/bin/bash
# 不重启换线上数值表（#1452）：把 master 上的 tables/*.tsv 传到游戏服，让正在跑的服务整份校验后换上、推给在线玩家的页面。
#
#   deploy/jvm/tables.sh          在主仓库 mir/ 的 master 上跑（表的改动要先提交、合进 master，sbt 测试过）
#   DRY=1 deploy/jvm/tables.sh    只做本地检查，列出要传的表，不连服务器
#
# 服务器上：表放在线上版本目录里（/opt/mir176/current/tables，服务端开服时也读它，见 ServerConfig 的 TABLES_DIR）。
# 先传到 current/tables.new，mir176ctl tables 让服务整份校验：过了才换上，并把 tables.new 挪成 tables；不过就删掉 tables.new，线上照旧。
# 下次部署是新的版本目录，里面没有 tables/，用的是编译进程序的那份（就是部署那一刻 master 上的表）；回滚到旧版本时它当时换上的表跟着回来。
# 只改了数值能这样换；改了表的列、加了新表要靠代码认，得发版（服务端会拒绝它不认识的表、键、列）。
set -euo pipefail
cd "$(dirname "$0")/../.."
H=${MIR_DEPLOY_HOST:-mir}
FLOCK=$(command -v flock || echo /opt/homebrew/bin/flock)

[[ $(git rev-parse --abbrev-ref HEAD) == master ]] || { echo "只从 master 换表（现在在 $(git rev-parse --abbrev-ref HEAD)）"; exit 1; }
git diff --quiet HEAD -- tables || { echo "tables/ 有没提交的改动，先提交、测试、合进 master"; exit 1; }
[[ -z $(git ls-files --others --exclude-standard -- tables) ]] || { echo "tables/ 有没加进 git 的文件：$(git ls-files --others --exclude-standard -- tables | tr '\n' ' ')"; exit 1; }
files=$(cd tables && ls -1 -- *.tsv)
echo "要换的表（master $(git rev-parse --short HEAD)，表最后改于 $(git log -1 --format='%h %ad %s' --date=format:'%m-%d %H:%M' -- tables)）："
echo "${files}" | sed 's/^/  /'
[[ ${DRY:-} == 1 ]] && { echo "（DRY=1：没连服务器）"; exit 0; }

# 和部署排同一个队：部署中途换了 current，表就写进了旧版本目录
exec 9>/tmp/mir176-deploy.lock
"${FLOCK}" -w 1800 9 || { echo "等别的部署超过 30 分钟，先看 pgrep -fl deploy/jvm/deploy.sh"; exit 1; }

echo "线上版本：$(ssh -o ConnectTimeout=10 "${H}" 'readlink /opt/mir176/current')"
# macOS 的 tar 默认会带 ._ 开头的扩展属性文件，服务端会当成不认识的表拒掉
# shellcheck disable=SC2086
COPYFILE_DISABLE=1 tar -C tables -cz ${files} | ssh -o ConnectTimeout=10 "${H}" 'sudo bash -c '"'"'
set -euo pipefail
cur=$(readlink -f /opt/mir176/current)
new=${cur}/tables.new
rm -rf "${new}"; mkdir -p "${new}"; tar -xz -C "${new}"; chmod -R a+rX "${new}"
if /opt/mir176/bin/mir176ctl tables "${new}"; then
  rm -rf "${cur}/tables.old"
  if [ -d "${cur}/tables" ]; then mv "${cur}/tables" "${cur}/tables.old"; fi
  mv "${new}" "${cur}/tables"; rm -rf "${cur}/tables.old"
  echo "表已放到 ${cur}/tables（重启也用它）"
else
  rm -rf "${new}"; exit 1
fi
'"'"

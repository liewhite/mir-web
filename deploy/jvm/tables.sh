#!/bin/bash
# 不重启换线上数值表（#1452）：把 master 上的 tables/*.tsv 传到游戏服，让正在跑的服务整份校验后换上、推给在线玩家的页面。
#
#   deploy/jvm/tables.sh          在主仓库 mir/ 的 master 上跑（表的改动要先提交、合进 master，sbt 测试过）
#   DRY=1 deploy/jvm/tables.sh    只做本地检查、列出和线上不同的表，不传
#
# 服务器上：表放在线上版本目录里（开服那一刻 /opt/mir176/current 指向的 releases/<版本>/tables，服务端开服时也读它，见 ServerConfig 的 TABLES_DIR）。
# 先传到 <版本>/tables.new，mir176ctl tables 读出原文交给服务整份校验：过了才换上，并把 tables.new 挪成 tables；不过就删掉 tables.new，线上照旧。
# 下次部署是新的版本目录，里面没有 tables/，用的是编译进程序的那份（就是部署那一刻 master 上的表）；回滚到旧版本时它当时换上的表跟着回来。
# 只改了数值能这样换；改了表的列、加了新表要靠代码认，得发版（服务端会拒绝它不认识的表、键、列）。
# 一次传 master 上的全部表：master 上若已提交了给下一版准备的数值，会一起换上线，所以先列出和线上不同的表看一眼。
# 线上版本还没有的表（master 上给下一版加的新表）不传、只列出来：线上服务端不认识它会整份拒绝，它等发版时跟代码一起上（#1607）。
set -euo pipefail
cd "$(dirname "$0")/../.."
H=${MIR_DEPLOY_HOST:-mir}
FLOCK=$(command -v flock || echo /opt/homebrew/bin/flock)

[[ $(git rev-parse --abbrev-ref HEAD) == master ]] || { echo "只从 master 换表（现在在 $(git rev-parse --abbrev-ref HEAD)）"; exit 1; }
git diff --quiet HEAD -- tables || { echo "tables/ 有没提交的改动，先提交、测试、合进 master"; exit 1; }
[[ -z $(git ls-files --others --exclude-standard -- tables) ]] || { echo "tables/ 有没加进 git 的文件：$(git ls-files --others --exclude-standard -- tables | tr '\n' ' ')"; exit 1; }
files=$(cd tables && ls -1 -- *.tsv)
echo "master $(git rev-parse --short HEAD)，表最后改于 $(git log -1 --format='%h %ad %s' --date=format:'%m-%d %H:%M' -- tables)"

# 线上现在用的表：版本目录里有 tables/ 就是它（热换过），没有就是那个版本编译进去的（版本目录名末尾是提交号）
rel=$(ssh -o ConnectTimeout=10 "${H}" 'basename "$(readlink -f /opt/mir176/current)"')
remote=$(ssh -o ConnectTimeout=10 "${H}" "cd /opt/mir176/releases/${rel} && if [ -d tables ]; then cd tables && sha256sum -- *.tsv; else echo BUILTIN; fi")
echo "线上版本 ${rel}"
skip=()
newkeys=()
# 键值表（列名第一格是「键」）master 上多出线上那份没有的键：线上旧版代码多半不认，整份会被拒（#1968 审查）。
# $1 表名，$2 线上那份的原文；有就列出并记进 newkeys
keys_of() { grep -v '^#' | awk -F'\t' 'NR==1{kv=($1=="键")} NR>1&&kv&&$1!=""{print $1}' | sort -u; }
check_keys() {
  local extra
  extra=$(comm -13 <(keys_of <<<"$2") <(keys_of < "tables/$1") | tr '\n' ' ')
  if [[ -n ${extra} ]]; then echo "    其中有线上那份没有的键：${extra}（线上版本不认就会整份拒绝，见 skill 第 6c 步「克隆里换回线上那份」）"; newkeys+=("$1"); fi
}
if [[ ${remote} == BUILTIN ]]; then
  base=${rel##*-}
  echo "线上用的是这个版本编译进去的表（提交 ${base}），和 master 比："
  for f in ${files}; do
    if ! git cat-file -e "${base}:tables/${f}" 2>/dev/null; then echo "  ${f}：线上没有这张表（新表要发版，这次不传）"; skip+=("${f}")
    elif ! git diff --quiet "${base}" HEAD -- "tables/${f}"; then echo "  ${f}：不同"; check_keys "${f}" "$(git show "${base}:tables/${f}")"; fi
  done
else
  echo "线上用的是热换过的表，和 master 比："
  for f in ${files}; do
    want=$(shasum -a 256 "tables/${f}" | cut -d' ' -f1)
    have=$(awk -v f="${f}" '$2==f{print $1}' <<<"${remote}")
    [[ -z ${have} ]] && { echo "  ${f}：线上没有这张表（新表要发版，这次不传）"; skip+=("${f}"); continue; }
    if [[ ${have} != "${want}" ]]; then
      echo "  ${f}：不同"
      check_keys "${f}" "$(ssh -o ConnectTimeout=10 "${H}" "cat /opt/mir176/releases/${rel}/tables/${f}")"
    fi
  done
fi
echo "（没列出的表和线上一样）"
[[ ${#newkeys[@]} -eq 0 ]] || echo "注意：${newkeys[*]} 有线上没有的键，照这样传多半整份被拒（线上照旧，不会坏）"
for f in "${skip[@]+"${skip[@]}"}"; do files=$(grep -vxF -- "${f}" <<<"${files}"); done
[[ ${DRY:-} == 1 ]] && { echo "（DRY=1：没传）"; exit 0; }

# 和部署排同一个队：部署中途换了 current，表就写进了旧版本目录
exec 9>/tmp/mir176-deploy.lock
"${FLOCK}" -w 1800 9 || { echo "等别的部署超过 30 分钟，先看 pgrep -fl deploy/jvm/deploy.sh"; exit 1; }

# macOS 的 tar 默认带 ._ 扩展属性文件（服务端会当成不认识的表拒掉）和 xattr 头（GNU tar 解包报警告）。
# 服务器上解包不保留 Mac 的属主、再交给登录账号，deploy.sh 清理旧版本目录时（不带 sudo）才删得掉（#1452 审查）。
# 换表超时（游戏线程 5 秒没回）时服务可能稍后仍会换上，这时不删 tables.new，留给人核对。
# shellcheck disable=SC2086
COPYFILE_DISABLE=1 tar --no-xattrs -C tables -cz ${files} | ssh -o ConnectTimeout=10 "${H}" 'sudo bash -c '"'"'
set -euo pipefail
cur=$(readlink -f /opt/mir176/current)
new=${cur}/tables.new
rm -rf "${new}"; mkdir -p "${new}"; tar --no-same-owner -xz -C "${new}"; chmod -R a+rX "${new}"; chown -R "${SUDO_USER}:" "${new}"
set +e; out=$(/opt/mir176/bin/mir176ctl tables "${new}" 2>&1); rc=$?; set -e
echo "${out}"
if [ ${rc} -eq 0 ]; then
  rm -rf "${cur}/tables.old"
  if [ -d "${cur}/tables" ]; then mv "${cur}/tables" "${cur}/tables.old"; fi
  mv "${new}" "${cur}/tables"; rm -rf "${cur}/tables.old"
  echo "表已放到 ${cur}/tables（重启也用它）"
elif printf "%s" "${out}" | grep -q "没有回应"; then
  echo "游戏线程没及时回话，服务稍后可能仍会换上：${new} 留着没删。看 journalctl -u mir176 | grep 数值表：换上了就把 ${new} 挪成 ${cur}/tables，没换就删掉它"
  exit 1
else
  rm -rf "${new}"; exit 1
fi
'"'"
# 完整历史（含每一版数值表）推到服务器上的备份仓库（#1692）；失败只警告，表已经换上
deploy/jvm/repo-backup.sh || echo "警告：仓库备份没成功（表已换上），之后单独跑 deploy/jvm/repo-backup.sh"

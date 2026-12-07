#!/bin/bash
# 把本机仓库的 master（全部提交历史，含每一版数值表）推到游戏服上的备份仓库（#1692）。
# 公开的 GitHub 仓库不带数值表数据（#1691），完整历史只在本机，所以每次更新（deploy.sh 发版、tables.sh 换表）成功后都推一次。
#
#   deploy/jvm/repo-backup.sh     单独跑也行（只读本机仓库，往服务器上推）
#
# 服务器上：/var/lib/mir176/backup/repo.git（裸仓库，属主 mir176；经 sudo -u mir176 git-receive-pack 写入）。
# 只增不改：备份仓库拒绝非快进和删分支，本机历史万一被改写或损坏，推不上去、旧备份原样留着（会报失败）。
# 每次只传新增的提交，几 KB 到几百 KB。
# 失败返回非 0；deploy.sh、tables.sh 只把它当警告，不影响已经完成的更新。
#
# 从备份取回某一版的表（在服务器上，或先 git clone 到本机）：
#   sudo -u mir176 git -C /var/lib/mir176/backup/repo.git log --oneline -- tables/drops.tsv
#   sudo -u mir176 git -C /var/lib/mir176/backup/repo.git show <提交>:tables/drops.tsv > /tmp/drops.tsv
# 整个仓库取回本机：
#   git clone --upload-pack='sudo -u mir176 git-upload-pack' mir:/var/lib/mir176/backup/repo.git mir-restore
set -euo pipefail
cd "$(dirname "$0")/../.."
# 只从主仓库推：主仓库不设远端；在克隆里（如热换时 git clone 主仓库、改回线上的表再跑 tables.sh）推会把克隆里的临时提交
# 推成备份的 master，之后主仓库推不上去（12-07 #1726 出过一次，手动 update-ref 改回）。
if [ -n "$(git remote)" ]; then
  echo "这是带远端的克隆（$(git remote | tr '\n' ' ')），不推仓库备份：备份只从主仓库推"
  exit 0
fi
H=${MIR_DEPLOY_HOST:-mir}
REPO=/var/lib/mir176/backup/repo.git
AS="sudo -u mir176"

ssh -o ConnectTimeout=10 "${H}" "${AS} bash -c '
set -e
if [ ! -d ${REPO} ]; then
  git init -q --bare ${REPO}
  git -C ${REPO} config receive.denyNonFastForwards true
  git -C ${REPO} config receive.denyDeletes true
fi'"
GIT_SSH_COMMAND="ssh -o ConnectTimeout=10" git push -q --receive-pack="${AS} git-receive-pack" "${H}:${REPO}" master:master 2>&1 || exit 1
remote=$(ssh -o ConnectTimeout=10 "${H}" "${AS} git -C ${REPO} rev-parse master")
local=$(git rev-parse master)
[[ ${remote} == "${local}" ]] || { echo "备份仓库的 master ${remote} 和本机 ${local} 不一致"; exit 1; }
echo "仓库已备份到 ${H}:${REPO}（master $(git rev-parse --short master)）"

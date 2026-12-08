#!/bin/bash
# 本机测试服（#1706，用户 12-07 定）：改了代码先在开发机上起一份，用线上库的副本，用户经 tailscale 登录人工测过再发版。
#
#   deploy/jvm/staging.sh            用当前检出（主仓库 master 或某个 worktree 分支）打包，拉一份线上库，重启测试服
#   KEEP_DB=1 deploy/jvm/staging.sh  同上，但不重拉线上库，接着用测试服现有的库（保留上一轮测试的进度）
#   deploy/jvm/staging.sh --db       只重拉线上库并重启（不打包）
#   deploy/jvm/staging.sh --restart  不打包、不换库，只重启（机器重启后测试服不会自己起来，用它拉起）
#   deploy/jvm/staging.sh --seed     不打包、不换库，只按造号说明重建测试账号并重启
#   deploy/jvm/staging.sh --stop     停测试服
#   deploy/jvm/staging.sh --status   看在不在跑、跑的哪个提交、访问地址
#
# 造号（用户 12-07 定）：每次启动前按 SEED（默认 staging/seed.json；可写几份、空格分开，一份一个账号）建测试账号和角色（mir176.jar seed，写法见 tools/TestSeed.scala），
# 账号已在就重置密码、删掉它原有的角色再建。说明文件不在就不造号、只提醒。
#
# 测试服只听 127.0.0.1:MIR_STAGING_PORT（默认 18186）。tailscaled 跑在 userspace 模式时，tailnet 里连到本机 tailscale IP
# 的 TCP 会被它转给 127.0.0.1 的同一端口，所以在 tailnet 里的设备上打开 http://<本机 tailscale IP>:18186 即可；不对局域网开放。
# 只读线上：在服务器上用 sqlite3 .backup 拷一份库（服务在写也一致）拉回本机，线上服务不停、不改。
# 测试服是独立的一份世界：存档写本机副本，不回写线上；下次不带 KEEP_DB 部署就被线上库盖掉。
#
# 目录 MIR_STAGING_DIR（默认主仓库的同级目录 staging/）：
#   app/        mir176.jar、web/（客户端页面）、tables/（数值表）、COMMIT —— 打包产物的拷贝，worktree 删了也照常跑
#   data/       mir.db（线上库副本）、backup/（服务端每天的备份）、admin.sock
#   secret      会话 cookie 签名密钥（第一次生成，之后沿用，重启后不用重新登录）
#   serve.log   服务端输出（每次启动追加）
#   pid
# 素材用主仓库的 public/assets（几个 G，不拷贝）。
set -euo pipefail
cd "$(dirname "$0")/../.."
ROOT=$(pwd)
MAIN=$(cd "$(git rev-parse --git-common-dir)/.." && pwd)
DIR=${MIR_STAGING_DIR:-$(dirname "${MAIN}")/staging}
PORT=${MIR_STAGING_PORT:-18186}
H=${MIR_DEPLOY_HOST:-mir}
export JAVA_HOME=${MIR_JAVA_HOME:-/opt/homebrew/opt/openjdk@21}
FLOCK=$(command -v flock || echo /opt/homebrew/bin/flock)
JAR=scala/server/target/scala-3.10.1/mir176.jar
MODE=${1:-deploy}
case ${MODE} in deploy|--db|--restart|--seed|--stop|--status) ;; *) echo "用法：$0 [--db | --restart | --seed | --stop | --status]"; exit 2 ;; esac

APP=${DIR}/app
DATA=${DIR}/data
mkdir -p "${DIR}"

# pid 文件里的进程还活着、而且确实是测试服的 jar
running_pid() {
  local p
  p=$(cat "${DIR}/pid" 2>/dev/null) || return 1
  ps -p "${p}" -o command= 2>/dev/null | grep -qF "${APP}/mir176.jar" || return 1
  echo "${p}"
}

ts_ip() {
  local sock
  sock=$(pgrep -lf tailscaled | grep -o -- '--socket=[^ ]*' | head -1 | cut -d= -f2 || true)
  tailscale ${sock:+--socket="${sock}"} ip -4 2>/dev/null | head -1 || true
}

status() {
  local p
  if p=$(running_pid); then
    echo "测试服在跑：pid ${p}，提交 $(cat "${APP}/COMMIT" 2>/dev/null || echo ?)，库拉自线上 $(cat "${DATA}/PULLED_AT" 2>/dev/null || echo ?)"
    local ip; ip=$(ts_ip)
    echo "地址：http://${ip:-<本机 tailscale IP>}:${PORT}/（tailnet 内）  本机：http://127.0.0.1:${PORT}/"
  else
    echo "测试服没在跑"
  fi
}

stop() {
  local p
  p=$(running_pid) || { rm -f "${DIR}/pid"; return 0; }
  echo "== 停测试服（pid ${p}，停服时会存档）"
  kill "${p}"
  for _ in $(seq 1 40); do kill -0 "${p}" 2>/dev/null || break; sleep 1; done
  if kill -0 "${p}" 2>/dev/null; then echo "40 秒没停下，强制结束"; kill -9 "${p}"; fi
  rm -f "${DIR}/pid"
}

pull_db() {
  echo "== 拉线上库副本（服务器上 sqlite3 .backup，线上不停）"
  mkdir -p "${DATA}"
  local tmp=${DATA}/mir.db.pull
  ssh "${H}" 'set -e; f=/tmp/mir176-staging-$$.db
    sudo -u mir176 sqlite3 -cmd ".timeout 10000" /var/lib/mir176/mir.db ".backup '"'"'$f'"'"'"
    sudo cat "$f"; sudo rm -f "$f"' > "${tmp}"
  [[ $(sqlite3 "${tmp}" 'PRAGMA quick_check') == ok ]] || { rm -f "${tmp}"; echo "拉下来的库校验不过"; exit 1; }
  rm -f "${DATA}/mir.db-wal" "${DATA}/mir.db-shm"
  mv "${tmp}" "${DATA}/mir.db"
  date '+%m-%d %H:%M' > "${DATA}/PULLED_AT"
  echo "库 $(du -h "${DATA}/mir.db" | cut -f1)，$(sqlite3 "${DATA}/mir.db" 'SELECT count(*) FROM characters WHERE deleted_at IS NULL') 个角色"
}

assets_dir() { (cd "${MAIN}/public/assets" && pwd -P); }

# 按造号说明建测试账号（测试服停着时跑，和开服一样用 app/tables 的数值表）
# SEED 可写几份说明、空格分开（要几个账号同时在线对打时，一份一个账号，#1773）
seed() {
  local f
  for f in ${SEED:-${DIR}/seed.json}; do
    [[ -f ${f} ]] || { echo "== 没有造号说明 ${f}，跳过"; continue; }
    echo "== 造号（${f}）"
    env MIR_STAGING=1 DATA_DIR="${DATA}" ASSETS_DIR="$(assets_dir)" TABLES_DIR="${APP}/tables" \
      "${JAVA_HOME}/bin/java" -Xmx512m -jar "${APP}/mir176.jar" seed "${f}" || { echo "造号失败，测试服没起"; exit 1; }
  done
}

start() {
  [[ -f ${APP}/mir176.jar ]] || { echo "还没打过包：先不带参数跑一次"; exit 1; }
  [[ -f ${DATA}/mir.db ]] || pull_db
  [[ -f ${DIR}/secret ]] || { (umask 077; /usr/bin/python3 -c 'import secrets; print(secrets.token_hex(24))' > "${DIR}/secret"); }
  local assets
  assets=$(assets_dir)
  echo "== 起测试服（127.0.0.1:${PORT}）"
  echo "---- $(date '+%F %T') 启动 $(cat "${APP}/COMMIT")" >> "${DIR}/serve.log"
  # 脱离当前 shell（调用方结束、会话重启都不带走它）；JVM 参数和线上 mir176.service 一致
  # cd 和 nohup 要用分号隔开：写成 `cd && nohup … &` 时 & 管的是整个 && 链，$! 成了中间那层 bash，它还占着调用方的输出管道
  (cd "${APP}"; nohup env HOST=127.0.0.1 PORT="${PORT}" DATA_DIR="${DATA}" ASSETS_DIR="${assets}" WEB_DIR="${APP}/web" \
      MIR_SESSION_SECRET="$(cat "${DIR}/secret")" \
      "${JAVA_HOME}/bin/java" -Xms128m -Xmx600m -XX:+UseG1GC -Dfile.encoding=UTF-8 -jar "${APP}/mir176.jar" serve \
      >> "${DIR}/serve.log" 2>&1 < /dev/null & echo $! > "${DIR}/pid")
  for _ in $(seq 1 150); do
    curl -sf -m 2 "http://127.0.0.1:${PORT}/healthz" >/dev/null && { status; return 0; }
    running_pid >/dev/null || break
    sleep 1
  done
  echo "测试服没起来："; tail -30 "${DIR}/serve.log"; exit 1
}

case ${MODE} in
  --status) status; exit 0 ;;
  --stop)   stop; status; exit 0 ;;
  --db)     stop; pull_db; seed; start; exit 0 ;;
  --restart) stop; start; exit 0 ;;
  --seed)   stop; seed; start; exit 0 ;;
esac

COMMIT=$(git rev-parse --short HEAD)
DIRTY=$(git status --porcelain --untracked-files=no | head -1)
echo "== 测试服打包 $(git rev-parse --abbrev-ref HEAD) $(git log --oneline -1)${DIRTY:+（含未提交的改动）}"
# 和 deploy.sh 共用一把锁：同一检出里同时打包会互相改 target/
exec 9>/tmp/mir176-deploy.lock
"${FLOCK}" -w 1800 9 || { echo "等别的部署超过 30 分钟，先看 pgrep -fl deploy/jvm"; exit 1; }
if ! (cd scala && SBT_OPTS="${SBT_OPTS:--Xmx4g}" sbt -batch server/assembly client/fullLinkJS) > "${DIR}/build.log" 2>&1; then
  grep -E '\[error\]' "${DIR}/build.log" | head -30; echo "打包失败（全文 ${DIR}/build.log），测试服没动"; exit 1
fi
test -f "${JAR}" && test -f scala/client/web/js/main.js || { echo "打包产物不全，测试服没动"; exit 1; }
exec 9>&-

stop
mkdir -p "${APP}"
cp "${JAR}" "${APP}/mir176.jar"
rsync -a --delete scala/client/web/ "${APP}/web/"
rsync -a --delete tables/ "${APP}/tables/"
echo "${COMMIT}${DIRTY:++未提交} ($(git rev-parse --abbrev-ref HEAD))" > "${APP}/COMMIT"
[[ ${KEEP_DB:-} == 1 && -f ${DATA}/mir.db ]] && echo "== 沿用测试服现有的库（拉自 $(cat "${DATA}/PULLED_AT" 2>/dev/null || echo ?)）" || pull_db
seed
start

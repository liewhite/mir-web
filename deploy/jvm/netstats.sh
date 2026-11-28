#!/bin/bash
# 玩家的网络和卡顿汇总（#1401）：在本机跑，ssh 到 kaojiang 取游戏服务日志里页面报的网络统计，交给 netstats.py 汇总。
#
#   deploy/jvm/netstats.sh              最近 2 小时，按 10 分钟一档
#   deploy/jvm/netstats.sh -H 6 -b 5    最近 6 小时，按 5 分钟一档
#   deploy/jvm/netstats.sh -a 账号       只看这个账号
#   deploy/jvm/netstats.sh -r           只打原始日志行（不汇总）
#
# 判断：同一时段好几个人一起断线/对时没回应 → 网络事件；只有个别人 → 他自己的网络或设备；
# 断线「判断」是页面自己报的：切到后台（手机切 App、锁屏）、页面卡住（设备忙）、网络。
# 线路（#1418）：「上线」行带玩家来源 IP，多取前 24 小时的「上线」行查每人当时的 IP；运营商用离线库 ip2region（第一次跑时下到
# ~/.cache/mir176/，下不来就只显示 IP 前两段）。出事那档几乎全是同一家运营商 → 那家到阿里云的线路问题。
set -euo pipefail
hours=2
bucket=10
acct=""
raw=0
while getopts "H:b:a:r" o; do
  case "${o}" in
    H) hours="${OPTARG}" ;;
    b) bucket="${OPTARG}" ;;
    a) acct="${OPTARG}" ;;
    r) raw=1 ;;
    *) echo "用法：$0 [-H 小时] [-b 档宽分钟] [-a 账号] [-r]"; exit 2 ;;
  esac
done
[[ "${hours}" =~ ^[0-9]+$ ]] || { echo "小时数要是整数：${hours}"; exit 2; }
here="$(cd "$(dirname "$0")" && pwd)"
lines=$(ssh -o ConnectTimeout=10 "${MIR_DEPLOY_HOST:-kaojiang}" \
  "sudo journalctl -u mir176 --since -${hours}h --no-pager -o short-iso | grep -E '网络统计 |断线经过 |毫秒没有消息，按掉线处理' || true
   sudo journalctl -u mir176 --since -$((hours + 24))h --no-pager -o short-iso | grep -E '上线 .*，来自 ' || true")
ipdb="${HOME}/.cache/mir176/ip2region_v4.xdb"
if [[ "${raw}" != 1 && ! -s "${ipdb}" ]]; then
  mkdir -p "$(dirname "${ipdb}")"
  curl -fsSL --retry 5 --retry-all-errors --max-time 120 -o "${ipdb}.part" \
    https://raw.githubusercontent.com/lionsoul2014/ip2region/master/data/ip2region_v4.xdb && mv "${ipdb}.part" "${ipdb}" \
    || { rm -f "${ipdb}.part"; echo "（IP 库下载失败，线路一栏只显示 IP 前两段）" >&2; }
fi
if [[ "${raw}" == 1 ]]; then
  if [[ -n "${acct}" ]]; then printf '%s\n' "${lines}" | grep -F -e "（${acct}）" -e " ${acct}：" || true
  else printf '%s\n' "${lines}"; fi
else
  printf '%s\n' "${lines}" | /usr/bin/python3 "${here}/netstats.py" -b "${bucket}" --ipdb "${ipdb}" ${acct:+-a "${acct}"}
fi

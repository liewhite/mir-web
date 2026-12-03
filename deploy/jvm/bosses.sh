#!/bin/bash
# 各 boss（含虎卫、鹰卫，#1404；名单见 mir/rules/Watch.scala；人机站点上 bot-ranks.tsv「boss报告」档的卧龙庄主、星王长老，#1620）现在活着还是几点刷（#1277）：在本机跑，ssh 到游戏服 mir 问正在跑的游戏服务。
#
#   deploy/jvm/bosses.sh          现状：每个 boss 刷怪点一行（活着的坐标和血量，死了的几点刷，没人进过的图进图即刷）；卧龙山庄一组一行（缺人的最早几点补齐）
#   deploy/jvm/bosses.sh log      最近 2 天的 boss 死亡、刷出、被诱惑记录（谁拿的归属、最后一下是谁、下次刷新时刻；卧龙山庄的另写掉了什么）
set -euo pipefail
case "${1:-}" in
  "")  ssh -o ConnectTimeout=10 "${MIR_DEPLOY_HOST:-mir}" /opt/mir176/bin/mir176ctl bosses ;;
  log) ssh -o ConnectTimeout=10 "${MIR_DEPLOY_HOST:-mir}" "sudo journalctl -u mir176 --since -2d --no-pager -o short-iso | grep -E 'boss (刷出|死亡|被诱惑)' || echo '最近 2 天没有 boss 记录'" ;;
  *)   echo "用法：$0 [log]"; exit 2 ;;
esac

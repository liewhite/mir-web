#!/usr/bin/env python3
"""汇总游戏服务日志里的网络统计（#1401）：标准输入读 `journalctl -o short-iso` 的行，打两张表。

- 按时段：每档里报告的人数、往返、没回应、卡住、断线按原因分，以及服务端判掉线的次数。
  同一档里好几个人同时「网络」断线或对时没回应，像是网络事件（机房、运营商）；只有个别人，多半是他自己的网络或设备。
- 按人：每个账号的往返分布、没回应、卡住、后台时长、断线按原因分。

行的写法在 scala/server/.../game/NetLog.scala（例句见 GameServerSpec），改了那边要跟着改这里的正则。
只用标准库（本机 /usr/bin/python3 是 3.9）。
"""
import argparse
import re
import statistics
import sys
from collections import defaultdict
from datetime import datetime

TIME = r"^(?P<t>\d{4}-\d\d-\d\dT\d\d:\d\d:\d\d)"
WHO = r"(?:(?P<char>[^（\s]+)（(?P<acct1>[^）]+)）|(?P<acct2>[^：\s]+))"
MINUTE = re.compile(
    TIME + r".*网络统计 " + WHO + r"：(?P<dev>[^，]+)，往返 (?:中位 (?P<p50>\d+) 毫秒、九成 (?P<p90>\d+)、最慢 (?P<max>\d+)（(?P<n>\d+) 次）|无样本)，"
    r"没回应 (?P<lost>\d+) 次；卡住 (?P<stalls>\d+) 次、最长 (?P<stall>[\d.]+) 秒；后台 (?P<hidden>[\d.]+) 秒；统计 (?P<span>[\d.]+) 秒"
)
REJOIN = re.compile(
    TIME + r".*断线经过 " + WHO + r"：(?P<dev>[^，]+)，断前 (?P<silent>[\d.]+) 秒没收到消息.*断开 (?P<outage>[\d.]+) 秒后连上，"
    r"关闭码 (?P<code>\d+)，判断：(?P<cause>\S+)"
)
DROPPED = re.compile(TIME + r".*连接 \d+（(?P<acct>[^）]+)）\d+ 毫秒没有消息，按掉线处理")
CAUSES = ["网络", "切到后台", "页面卡住", "服务器重启", "页面重新同步"]
SLOW_MS = 500


def account(m):
    return m.group("acct1") or m.group("acct2")


def bucket_of(t, minutes):
    d = datetime.fromisoformat(t)
    return d.replace(minute=d.minute - d.minute % minutes, second=0).strftime("%m-%d %H:%M")


def med(xs):
    return int(statistics.median(xs)) if xs else None


def show(x):
    return "-" if x is None else str(x)


def width(s):
    return sum(2 if ord(ch) > 127 else 1 for ch in str(s))


def table(header, rows):
    w = [max(width(r[i]) for r in [header] + rows) for i in range(len(header))]
    for r in [header] + rows:
        print("  ".join(str(c) + " " * (w[i] - width(c)) for i, c in enumerate(r)).rstrip())


def main():
    ap = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    ap.add_argument("-b", "--bucket", type=int, default=10, help="按时段汇总的档宽（分钟，默认 10）")
    ap.add_argument("-a", "--account", help="只看这个账号")
    args = ap.parse_args()
    if not 1 <= args.bucket <= 60 or 60 % args.bucket:
        sys.exit("档宽要能整除 60 分钟")

    minutes, rejoins, drops = [], [], []
    for line in sys.stdin:
        m = MINUTE.search(line) or REJOIN.search(line)
        if m and (not args.account or account(m) == args.account):
            (minutes if "lost" in m.groupdict() else rejoins).append(m)
            continue
        d = DROPPED.search(line)
        if d and (not args.account or d.group("acct") == args.account):
            drops.append(d)
    if not minutes and not rejoins and not drops:
        print("这段时间没有网络统计（#1401 部署后才开始记）")
        return

    # ---- 按时段 ----
    by_bucket = defaultdict(lambda: {"people": set(), "p50": [], "slow": set(), "lost": set(), "stall": set(),
                                     "net": set(), "causes": defaultdict(int), "dropped": 0})
    for m in minutes:
        b = by_bucket[bucket_of(m.group("t"), args.bucket)]
        who = account(m)
        b["people"].add(who)
        if m.group("p50"):
            b["p50"].append(int(m.group("p50")))
            if int(m.group("p90")) > SLOW_MS:
                b["slow"].add(who)
        if int(m.group("lost")) > 0:
            b["lost"].add(who)
        if int(m.group("stalls")) > 0:
            b["stall"].add(who)
    for m in rejoins:
        b = by_bucket[bucket_of(m.group("t"), args.bucket)]
        b["causes"][m.group("cause")] += 1
        if m.group("cause") == "网络":
            b["net"].add(account(m))
    for d in drops:
        by_bucket[bucket_of(d.group("t"), args.bucket)]["dropped"] += 1

    print(f"== 按时段（每 {args.bucket} 分钟；九成往返超过 {SLOW_MS} 毫秒算慢；★ 三人以上同时网络断线或对时没回应，像网络事件）==")
    rows = []
    for k in sorted(by_bucket):
        b = by_bucket[k]
        hit = b["net"] | b["lost"]
        causes = "、".join(f"{c} {b['causes'][c]}" for c in CAUSES if b["causes"].get(c)) or "-"
        rows.append([k + (" ★" if len(hit) >= 3 else ""), len(b["people"]), show(med(b["p50"])), len(b["slow"]),
                     len(b["lost"]), len(b["stall"]), causes, b["dropped"]])
    table(["时段", "报告人数", "往返中位", "慢的人", "没回应的人", "卡住的人", "页面报的断线", "服务端判掉线"], rows)

    # ---- 按人 ----
    people = defaultdict(lambda: {"names": set(), "dev": set(), "n": 0, "p50": [], "p90": 0, "max": 0, "lost": 0,
                                  "stalls": 0, "stall": 0.0, "hidden": 0.0, "causes": defaultdict(int), "dropped": 0})
    for m in minutes:
        p = people[account(m)]
        p["n"] += 1
        p["dev"].add(m.group("dev"))
        if m.group("char"):
            p["names"].add(m.group("char"))
        if m.group("p50"):
            p["p50"].append(int(m.group("p50")))
            p["p90"] = max(p["p90"], int(m.group("p90")))
            p["max"] = max(p["max"], int(m.group("max")))
        p["lost"] += int(m.group("lost"))
        p["stalls"] += int(m.group("stalls"))
        p["stall"] = max(p["stall"], float(m.group("stall")))
        p["hidden"] += float(m.group("hidden"))
    for m in rejoins:
        p = people[account(m)]
        p["dev"].add(m.group("dev"))
        p["causes"][m.group("cause")] += 1
    for d in drops:
        people[d.group("acct")]["dropped"] += 1

    print()
    print("== 按人（往返：每分钟中位的中位 / 最差一分钟的九成 / 最慢一次，毫秒）==")
    rows = []
    for acct in sorted(people, key=lambda a: (-sum(people[a]["causes"].values()) - people[a]["dropped"], a)):
        p = people[acct]
        who = acct + (f"（{'、'.join(sorted(p['names']))}）" if p["names"] else "")
        causes = "、".join(f"{c} {p['causes'][c]}" for c in CAUSES if p["causes"].get(c)) or "-"
        trip = f"{show(med(p['p50']))}/{p['p90'] or '-'}/{p['max'] or '-'}"
        rows.append([who, "、".join(sorted(p["dev"])) or "-", p["n"], trip, p["lost"],
                     f"{p['stalls']} 次/最长 {p['stall']:.1f} 秒", f"{p['hidden'] / 60:.1f} 分", causes, p["dropped"]])
    table(["账号（角色）", "设备", "报告分钟数", "往返", "没回应", "卡住", "后台", "页面报的断线", "服务端判掉线"], rows)


if __name__ == "__main__":
    main()

#!/usr/bin/env python3
"""汇总游戏服务日志里的网络统计（#1401）：标准输入读 `journalctl -o short-iso` 的行，打两张表。

- 按时段：每档里报告的人数、往返、没回应、卡住、断线按原因分，以及服务端判掉线的次数。
  同一档里好几个人同时「网络」断线或对时没回应，像是网络事件（机房、运营商）；只有个别人，多半是他自己的网络或设备。
- 按人：每个账号的往返分布、没回应、卡住、后台时长、断线按原因分；画面（#1905）：帧率、每帧耗时、掉帧、刷新率、画布和显卡。
- 线路（#1418）：「上线」行带的来源 IP 用离线 IP 库（ip2region 的 xdb，netstats.sh 下到 ~/.cache/mir176/）查省份和运营商；
  按时段表里列出出事那几档受影响的人各在哪家运营商（受影响/报告人数），一眼看出是不是同一条线路。没有 IP 库时只显示 IP 前两段。

行的写法在 scala/server/.../game/NetLog.scala（例句见 GameServerSpec），改了那边要跟着改这里的正则。
只用标准库（本机 /usr/bin/python3 是 3.9）。
"""
import argparse
import bisect
import re
import socket
import statistics
import struct
import sys
from collections import defaultdict
from datetime import datetime

TIME = r"^(?P<t>\d{4}-\d\d-\d\dT\d\d:\d\d:\d\d)"
WHO = r"(?:(?P<char>[^（\s]+)（(?P<acct1>[^）]+)）|(?P<acct2>[^：\s]+))"
MINUTE = re.compile(
    TIME + r".*网络统计 " + WHO + r"：(?P<dev>[^，]+)，往返 (?:中位 (?P<p50>\d+) 毫秒、九成 (?P<p90>\d+)、最慢 (?P<max>\d+)（(?P<n>\d+) 次）|无样本)，"
    r"没回应 (?P<lost>\d+) 次；卡住 (?P<stalls>\d+) 次、最长 (?P<stall>[\d.]+) 秒；后台 (?P<hidden>[\d.]+) 秒；统计 (?P<span>[\d.]+) 秒"
    r"(?:；画面 每秒 (?P<fps>[\d.]+) 帧（(?P<frames>\d+) 帧）、每帧耗时 中位 (?P<w50>[\d.]+) 毫秒、九成 (?P<w90>[\d.]+)、最慢 (?P<wmax>[\d.]+)"
    r"、掉帧 (?P<hitches>\d+) 次、刷新约 (?P<hz>\d+) Hz)?"
    r"(?:；显示 画布 (?P<cw>\d+)×(?P<ch>\d+)、像素比 (?P<dpr>[\d.]+)、显卡 (?P<gpu>.*))?"
)
# 显卡名里有这些字样是软件渲染（浏览器没开硬件加速），按人表里标出来
SOFTWARE_GPU = re.compile(r"SwiftShader|llvmpipe|Software|Basic Render|无 WebGL", re.I)
REJOIN = re.compile(
    TIME + r".*断线经过 " + WHO + r"：(?P<dev>[^，]+)，断前 (?P<silent>[\d.]+) 秒没收到消息.*断开 (?P<outage>[\d.]+) 秒后连上，"
    r"关闭码 (?P<code>\d+)，判断：(?P<cause>\S+)"
)
DROPPED = re.compile(TIME + r".*连接 \d+（(?P<acct>[^）]+)）\d+ 毫秒没有消息，按掉线处理")
JOINED = re.compile(TIME + r".*上线 [^（\s]+（(?P<acct>[^）]+)）.*，来自 (?P<ip>[0-9A-Fa-f.:]+)，在线 \d+ 人")
CAUSES = ["网络", "切到后台", "页面卡住", "服务器重启", "页面重新同步"]
SLOW_MS = 500


class IpBook:
    """ip2region v4 xdb（头 256 字节 + 256×256 向量索引，每段 14 字节：起止 IP、数据长度、数据位置，小端）。"""

    def __init__(self, path):
        self.buf = None
        if path:
            try:
                with open(path, "rb") as f:
                    self.buf = f.read()
            except OSError:
                pass

    def region(self, ip):
        """「中国|省|市|运营商|CN」；查不到或不是 IPv4 返回 None"""
        try:
            n = struct.unpack(">I", socket.inet_aton(ip))[0]
        except OSError:
            return None
        if not self.buf:
            return None
        s, e = struct.unpack_from("<II", self.buf, 256 + ((n >> 24) * 256 + ((n >> 16) & 255)) * 8)
        lo, hi = 0, (e - s) // 14
        while s and lo <= hi:
            mid = (lo + hi) // 2
            a, b, ln, ptr = struct.unpack_from("<IIHI", self.buf, s + mid * 14)
            if n < a:
                hi = mid - 1
            elif n > b:
                lo = mid + 1
            else:
                return self.buf[ptr:ptr + ln].decode("utf-8", "replace")
        return None

    def isp(self, ip):
        """运营商（电信/联通/移动/…），按时段归堆用"""
        r = self.region(ip)
        if not r:
            return "未知"
        f = r.split("|")
        return f[3] if f[0] == "中国" and f[3] != "0" else f[0]

    def label(self, ip):
        """按人表里的一格：省份+运营商（IP 前两段）"""
        head = ".".join(ip.split(".")[:2]) if "." in ip else ip
        r = self.region(ip)
        if not r:
            return head
        f = r.split("|")
        if f[0] == "中国":
            prov = "" if f[1] == "0" else re.sub(r"(省|市|壮族自治区|回族自治区|维吾尔自治区|自治区|特别行政区)$", "", f[1])
            return f"{prov}{'' if f[3] == '0' else f[3]}（{head}）"
        return f"{f[0]}（{head}）"


class Whereabouts:
    """每个账号各时刻用的 IP：取那一刻之前最近一次「上线」的 IP（之前没有就取之后第一次）。"""

    def __init__(self, joins):
        self.by = defaultdict(list)
        for m in joins:
            self.by[m.group("acct")].append((m.group("t"), m.group("ip")))
        for v in self.by.values():
            v.sort()

    def ip_at(self, acct, t):
        v = self.by.get(acct)
        if not v:
            return None
        i = bisect.bisect_right(v, (t, "\uffff"))
        return v[max(i - 1, 0)][1]


def account(m):
    return m.group("acct1") or m.group("acct2")


def bucket_of(t, minutes):
    d = datetime.fromisoformat(t)
    return d.replace(minute=d.minute - d.minute % minutes, second=0).strftime("%m-%d %H:%M")


def isp_split(isp, hit):
    """这一档受影响的人按运营商分：「电信 9/12、移动 0/20」，受影响多的在前；没人受影响写 -"""
    if not hit:
        return "-"
    total, bad = defaultdict(int), defaultdict(int)
    for who, k in isp.items():
        total[k] += 1
        bad[k] += who in hit
    return "、".join(f"{k} {bad[k]}/{total[k]}" for k in sorted(total, key=lambda k: (-bad[k], -total[k], k)))


def med(xs):
    return int(statistics.median(xs)) if xs else None


def frames_cell(p):
    """按人表的「画面」格：每分钟帧率的中位 / 最差一分钟；每帧耗时中位的中位 / 最差一分钟的九成；掉帧合计；估计刷新率取各分钟的中位"""
    if not p["fps"]:
        return "-"
    hz = statistics.median_high(p["hz"])
    return (f"{statistics.median(p['fps']):.0f}/{min(p['fps']):.0f} 帧、耗时 {statistics.median(p['w50']):.1f}/{max(p['w90']):.1f} 毫秒、"
            f"掉帧 {p['hitches']}、{hz} Hz")


def screen_cell(p):
    """按人表的「画布·显卡」格：最近一次报的；软件渲染标 ⚠"""
    s = p["screen"]
    if not s:
        return "-"
    cw, ch, dpr, gpu = s
    warn = "⚠软件渲染 " if SOFTWARE_GPU.search(gpu) else ""
    return f"{cw}×{ch}@{dpr} {warn}{gpu}"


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
    ap.add_argument("--ipdb", help="ip2region v4 xdb 文件（查运营商；没有就只显示 IP 前两段）")
    args = ap.parse_args()
    if not 1 <= args.bucket <= 60 or 60 % args.bucket:
        sys.exit("档宽要能整除 60 分钟")

    minutes, rejoins, drops, joins = [], [], [], []
    for line in sys.stdin:
        j = JOINED.search(line)
        if j:
            if not args.account or j.group("acct") == args.account:
                joins.append(j)
            continue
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
    book, where = IpBook(args.ipdb), Whereabouts(joins)

    def isp_of(acct, t):
        ip = where.ip_at(acct, t)
        return book.isp(ip) if ip else "未知"

    # ---- 按时段 ----
    by_bucket = defaultdict(lambda: {"people": set(), "p50": [], "slow": set(), "lost": set(), "stall": set(),
                                     "net": set(), "causes": defaultdict(int), "dropped": 0, "isp": {}})
    for m in minutes:
        b = by_bucket[bucket_of(m.group("t"), args.bucket)]
        who = account(m)
        b["people"].add(who)
        b["isp"].setdefault(who, isp_of(who, m.group("t")))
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
            b["isp"].setdefault(account(m), isp_of(account(m), m.group("t")))
    for d in drops:
        by_bucket[bucket_of(d.group("t"), args.bucket)]["dropped"] += 1

    print(f"== 按时段（每 {args.bucket} 分钟；九成往返超过 {SLOW_MS} 毫秒算慢；★ 三人以上同时网络断线或对时没回应，像网络事件）==")
    rows = []
    for k in sorted(by_bucket):
        b = by_bucket[k]
        hit = b["net"] | b["lost"]
        causes = "、".join(f"{c} {b['causes'][c]}" for c in CAUSES if b["causes"].get(c)) or "-"
        rows.append([k + (" ★" if len(hit) >= 3 else ""), len(b["people"]), show(med(b["p50"])), len(b["slow"]),
                     len(b["lost"]), len(b["stall"]), causes, b["dropped"], isp_split(b["isp"], hit)])
    table(["时段", "报告人数", "往返中位", "慢的人", "没回应的人", "卡住的人", "页面报的断线", "服务端判掉线",
           "受影响的人在哪家（受影响/报告）"], rows)

    # ---- 按人 ----
    people = defaultdict(lambda: {"names": set(), "dev": set(), "n": 0, "p50": [], "p90": 0, "max": 0, "lost": 0,
                                  "stalls": 0, "stall": 0.0, "hidden": 0.0, "causes": defaultdict(int), "dropped": 0,
                                  "ips": set(), "fps": [], "w50": [], "w90": [], "hitches": 0, "hz": [],
                                  "screen": None})
    for m in minutes:
        p = people[account(m)]
        ip = where.ip_at(account(m), m.group("t"))
        if ip:
            p["ips"].add(ip)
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
        if m.group("fps"):
            p["fps"].append(float(m.group("fps")))
            p["w50"].append(float(m.group("w50")))
            p["w90"].append(float(m.group("w90")))
            p["hitches"] += int(m.group("hitches"))
            p["hz"].append(int(m.group("hz")))
        if m.group("gpu") is not None:
            p["screen"] = (m.group("cw"), m.group("ch"), m.group("dpr"), m.group("gpu").strip())
    for m in rejoins:
        p = people[account(m)]
        p["dev"].add(m.group("dev"))
        p["causes"][m.group("cause")] += 1
    for d in drops:
        people[d.group("acct")]["dropped"] += 1

    print()
    print("== 按人（往返：每分钟中位的中位 / 最差一分钟的九成 / 最慢一次，毫秒；"
          "画面：每秒帧数 中位/最差一分钟、每帧耗时 中位/最差一分钟的九成、掉帧（两帧隔超过 50 毫秒）合计、估计刷新率）==")
    rows = []
    for acct in sorted(people, key=lambda a: (-sum(people[a]["causes"].values()) - people[a]["dropped"], a)):
        p = people[acct]
        who = acct + (f"（{'、'.join(sorted(p['names']))}）" if p["names"] else "")
        causes = "、".join(f"{c} {p['causes'][c]}" for c in CAUSES if p["causes"].get(c)) or "-"
        trip = f"{show(med(p['p50']))}/{p['p90'] or '-'}/{p['max'] or '-'}"
        line = "、".join(sorted({book.label(ip) for ip in p["ips"]})) or "-"
        rows.append([who, "、".join(sorted(p["dev"])) or "-", line, p["n"], trip, p["lost"],
                     f"{p['stalls']} 次/最长 {p['stall']:.1f} 秒", f"{p['hidden'] / 60:.1f} 分", causes, p["dropped"],
                     frames_cell(p), screen_cell(p)])
    table(["账号（角色）", "设备", "线路", "报告分钟数", "往返", "没回应", "卡住", "后台", "页面报的断线", "服务端判掉线",
           "画面", "画布·显卡"], rows)


if __name__ == "__main__":
    main()

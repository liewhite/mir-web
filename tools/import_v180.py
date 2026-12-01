"""生成 1.80 魔龙系列的补充表 tools/data/v180-molong.json（#1313，一次性导入，结果进仓库）。
魔龙怪（刀兵、破甲兵、射手、巨蛾、力士、战将、教主）#1540 起只在数值表 tables/monsters.tsv（外观照 GeeM2 数据库、数值按用户 11-25 #1245 认可的强度，
来历写在表的备注列），这里不再生成怪。

来源（都不进仓库）：
- 地图文件：1.80 官方客户端镜像 qigedashen/mir2-1.80-mirror 的 Map，放本机 raw/c180/Map/（魔龙城以官方为准）。
- 地图门、NPC 位置：cjlaaa/Mir2-GeeM2 的 Envir/mapinfo.txt、merchant.txt（UTF-8）；刷怪当初照 mongen.txt，#1528 起在 tables/spawns.tsv。

用法：uv run --no-project --with numpy python import_v180.py <GeeM2 目录>
"""
from __future__ import annotations

import json
import re
import sys
from pathlib import Path

from catalog import CATALOG, EXTRA_DIR, map_file
from wemade import MapFile

# 地图编号、名字、标记（mapinfo.txt 原样）
MAPS = [
    ("6", "魔龙城", ""), ("B357", "魔龙军营", "DAY"), ("GA1", "魔龙宫殿", "DAY"),
    ("61", "魔龙东郊", ""), ("62", "魔龙西郊", ""), ("63", "魔龙岭", ""),
    ("64", "魔龙谷", "NORECALL NORECONNECT(63)"), ("65", "龙源血路", "NORECALL NORECONNECT(63)"),
    ("66", "魔龙血域", "NORECALL NORECONNECT(63)"),
    ("611", "东林间胜地", ""), ("621", "西林间胜地", ""), ("612", "魔龙旧寨", ""), ("613", "魔龙祭坛", ""),
    ("622", "魔龙沼泽", ""), ("632", "东魔龙关", "NORECALL NORECONNECT(63)"),
    ("631", "西魔龙关", "NORECALL NORECONNECT(63)"),
]
# GeeM2 MiniMap.txt（核对过 1.76 素材的 mmap 里有这些帧）
MINIMAPS = {"6": 191, "61": 192, "611": 193, "612": 194, "613": 195, "62": 196, "621": 197, "622": 198,
            "63": 199, "631": 200, "632": 201, "64": 202, "65": 203, "66": 204}
# GeeM2 mapinfo 里写错的门（落点或起点不是可走格，照同一扇门其他格子的规律改）：(图, x, y) -> (x, y, 去的图, tx, ty)
GATE_FIXES = {
    ("622", 265, 36): ("622", 265, 36, "63", 258, 365),
    ("622", 621, 40): ("622", 261, 40, "63", 255, 369),
    ("622", 620, 41): ("622", 260, 41, "63", 254, 370),
    ("63", 255, 369): ("63", 255, 369, "622", 262, 41),
    ("63", 254, 370): ("63", 254, 370, "622", 261, 42),
}


# 刷怪点（GeeM2 mongen.txt；高级魔龙怪只刷魔龙血域、龙源血路少量 #1245，刷新高级 1 小时、小怪 10 分钟 #1437）
# #1528 起写在 tables/spawns.tsv（唯一来源），这里不再生成。

# 魔龙城的 NPC（GeeM2 merchant.txt 的位置和外观）：卖的东西照盟重对应的店（数据表里已有的物品、本服已定的价钱），
# GeeM2 的货单是它自己改过的（祖玛装、1.85 物品），不用。
# (图, x, y, 名字, 外观, [(盟重的图, 店名)] 或 "storage")
MERCHANTS = [
    ("6", 138, 154, "魔龙城杂货店", 17, [("3", "小贩")]),
    ("6", 129, 143, "魔龙城药店", 22, [("3", "药店老板")]),
    ("6", 106, 136, "魔龙城武器店", 28, [("0151", "武器店老板")]),
    ("6", 113, 126, "魔龙城首饰店", 20, [("0154", "项链店老板"), ("0154", "手镯店老板"), ("0154", "戒指店老板")]),
    ("6", 94, 156, "仓库管理员", 17, "storage"),
    ("6", 108, 162, "魔龙城服装店", 20, [("0155", "布衣店老板")]),
    ("63", 254, 40, "向导", 15, [("3", "药店老板")]),
    ("63", 256, 42, "仓库保管员", 5, "storage"),
]

ROUTE = re.compile(r"^\s*(\S+)\s+(\d+)[\s,]+(\d+)\s*->\s*(\S+)\s+(\d+)[\s,]+(\d+)")


def main() -> None:
    geem2 = Path(sys.argv[1]) / "Envir"
    cat = json.loads(CATALOG.read_text())
    ids = {m[0] for m in MAPS}
    files = {i: MapFile.load(map_file(i)) for i in ids}

    def walkable(m: str, x: int, y: int) -> bool:
        f = files[m]
        return 0 <= x < f.width and 0 <= y < f.height and bool(f.walkable[x, y])

    maps = [{"id": i, "asset": i, "title": t, "flags": fl, "width": files[i].width, "height": files[i].height}
            for i, t, fl in MAPS]

    routes = []
    for line in (geem2 / "mapinfo.txt").read_text().splitlines():
        if not (r := ROUTE.match(line)):
            continue
        a, x, y, b, tx, ty = r.groups()
        if a not in ids:
            continue
        x, y, tx, ty = map(int, (x, y, tx, ty))
        a, x, y, b, tx, ty = GATE_FIXES.get((a, x, y), (a, x, y, b, tx, ty))
        if b not in ids or not walkable(a, x, y) or not walkable(b, tx, ty):
            raise SystemExit(f"门不对：{line.strip()}")
        routes.append({"from": a, "x": x, "y": y, "to": b, "tx": tx, "ty": ty})

    shops = {(m["map"], m["name"]): m for m in cat["merchants"]}
    merchants = []
    for mp, x, y, name, look, src in MERCHANTS:
        if src == "storage":
            merchants.append({"map": mp, "x": x, "y": y, "name": name, "appearance": look, "castle": 0,
                              "service": "storage", "item_modes": [], "goods": []})
            continue
        modes, goods = [], []
        for key in src:
            s = shops[key]
            modes += [m for m in s["item_modes"] if m not in modes]
            goods += [g for g in s["goods"] if g["name"] not in {x["name"] for x in goods}]
        merchants.append({"map": mp, "x": x, "y": y, "name": name, "appearance": look, "castle": 0,
                          "service": "shop", "item_modes": modes, "goods": goods})

    out = {
        "_说明": "1.80 魔龙系列（#1313），由 tools/import_v180.py 生成，格式同 ref/Mir176 catalog.json，见 tools/catalog.py",
        "maps": maps, "routes": routes, "merchants": merchants,
        "minimaps": [{"map": m, "image": i} for m, i in MINIMAPS.items()],
    }
    EXTRA_DIR.mkdir(exist_ok=True)
    (EXTRA_DIR / "v180-molong.json").write_text(json.dumps(out, ensure_ascii=False, indent=1) + "\n")
    print(f"地图 {len(maps)}、门 {len(routes)}、NPC {len(merchants)}")


if __name__ == "__main__":
    main()

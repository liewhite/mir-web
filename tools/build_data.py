"""把 Mir176 的 1.76 数据表编译成游戏用的 game.json（只留用得到的字段）。

用法：python3 build_data.py   输出 public/assets/data/game.json
"""
from __future__ import annotations

import json
from pathlib import Path

from build_assets import OUT, bump_version, game_maps
from catalog import load_catalog
from monsters import ACT, action_table, monster_lib, monster_offset

ROOT = Path(__file__).resolve().parent.parent
EXP = ROOT / "ref/Mir176/content/level-experience.json"


# ---------------- 地区（怪物图鉴分组，#1384） ----------------
# 传送菜单 12-01 起是数值表 tables/teleports.tsv（#1532，mir176 手动编辑，换表即生效），不在 game.json，这里不再生成；
# 下面的城、入口只用来从城里沿传送点走遍地图、给图鉴分地区（地区名和传送菜单的分组一样起）。

# 城：图编号、名字（坐标是 BFS 的起点，和传送菜单里城的落点一样）
# 白日门、封魔谷、苍月岛数据表里没有路通过去（原版靠 NPC 传送），只能从传送菜单进（#1144）
TOWNS = [
    ("0", "比奇省", 333, 272), ("3", "盟重省", 350, 340),
    ("11", "白日门", 178, 325), ("4", "封魔谷", 241, 230), ("5", "苍月岛", 140, 325),
    # 1.80 魔龙城（#1313，补充表 tools/data/v180-molong.json）：国服从盟重找 NPC 传过去，本服只从传送菜单进
    ("6", "魔龙城", 124, 156),
]
# 不在任何城后面、也没有路进去的打怪地图：自成一个地区（未知暗殿、不归路；幻境 #1317 原版从盟重找老兵进一层，本服只从传送菜单进）
ENTRIES = [("M001", 139, 140), ("T1341", 20, 21), ("H001", 73, 67)]
# 地区名：按「出城后第一张图」起名；没列出的用那张图的标题去掉「一层/入口/大殿/出入口」
REGION_NAMES = {
    "D001": "骷髅洞", "1": "沃玛", "D401": "废矿", "D601": "地牢", "D701": "香石古墓",
    "0157": "祖玛寺庙", "D710": "石墓（猪洞）",
    "12": "丛林迷宫·赤月", "D2000": "封魔矿区·封魔殿", "B341": "封魔皇宫·姻缘",
    "H001": "幻境",
    # 魔龙东郊、西郊两条路合成一组（用户 11-26）
    "61": "魔龙", "62": "魔龙",
}


def ranked_monsters(rank: str) -> set[str]:
    """数值表 monster-ranks.tsv 里某档位的怪名（# 开头是说明，第一行非说明的是列名）。"""
    lines = [l.rstrip("\r\n") for l in (ROOT / "tables" / "monster-ranks.tsv").read_text(encoding="utf-8").splitlines()]
    rows = [l.split("\t") for l in lines if l.strip() and not l.startswith("#")]
    head = [c.strip() for c in rows[0]]
    name, tier = head.index("怪名"), head.index("档位")
    return {r[name].strip() for r in rows[1:] if len(r) > tier and r[tier].strip() == rank}


# boss 名单（import_v180_drops.py 用：boss 不按小怪的爆率套）
BOSSES = ranked_monsters("boss")
# 迷宫门照原版改的地方（Mir176 数据表与 1.76 服务端 MapInfo 不同处；核对见 #1315）：(图, x, y) -> (去的图, x, y)
ROUTE_FIXES = {
    # 祖玛阁第一格的这扇门数据表直通祖玛六层大厅（等于跳过迷宫），原版通往迷宫另一格
    ("D5061", 66, 16): ("D5062", 85, 12),
}
# 门那格补画的样子（地图里没画门的，取值见 scala mir.data.GateLook；幻境的在 import_huanjing.py LOOKS）：(图, x, y) -> 样子
ROUTE_LOOKS = {
    # 石墓七层去桃源之门：原版要尸王钻出留下的坑才能进（NEEDHOLE），地上没画，补画坑、门常开（#1352）
    ("D717", 80, 28): "zombie-pit",
}
# 刷怪点不在 game.json：#1528 起游戏服直接读数值表 tables/spawns.tsv（本服挪过的、改过刷新的行在表的备注列），
# 这里的 cat["spawns"] 也是 catalog.load_catalog 从那张表读的，地区按它算。


def fixed_routes(cat: dict) -> list[dict]:
    """数据表的传送点，套上 ROUTE_FIXES 和 ROUTE_LOOKS；每条都得对上数据表里的一扇门，对不上（数据表变了）就报错。"""
    out = []
    for r in cat["routes"]:
        key = (r["from"], r["x"], r["y"])
        if key in ROUTE_FIXES:
            to, tx, ty = ROUTE_FIXES[key]
            r = r | {"to": to, "tx": tx, "ty": ty}
        if key in ROUTE_LOOKS:
            r = r | {"look": ROUTE_LOOKS[key]}
        out.append(r)
    gates = {(r["from"], r["x"], r["y"]) for r in cat["routes"]}
    for name, table in (("ROUTE_FIXES", ROUTE_FIXES), ("ROUTE_LOOKS", ROUTE_LOOKS)):
        if missing := set(table) - gates:
            raise SystemExit(f"{name} 对不上数据表的门：{sorted(missing)}")
    return out


class Walk:
    """从比奇出发沿传送点走遍所有地图（BFS），记下每张图从哪条路先到、属于哪个地区。
    比奇走不到的从 TOWNS、ENTRIES 依次接着搜（先搜完比奇，原有地图的来路不变）。
    地区 = 沿来路往回找，最后一座城之后的第一张图（地区入口）；路上没有城（ENTRIES 搜到的）就是起点那张。
    怪物图鉴的地区（regions）用。"""

    def __init__(self, cat: dict, maps: dict[str, str]):
        self.towns = [t for t in TOWNS if t[0] in maps]  # 本机没有地图文件的城（如没下 1.80 魔龙城）不列
        self.town_ids = {t[0] for t in self.towns}
        self.seeds = {t[0]: (t[2], t[3]) for t in self.towns} | {e[0]: (e[1], e[2]) for e in ENTRIES}
        self.titles = {m["id"]: m["title"] for m in cat["maps"]}
        self.routes: dict[str, list[dict]] = {}
        for r in fixed_routes(cat):
            if r["from"] in maps and r["to"] in maps:
                self.routes.setdefault(r["from"], []).append(r)
        self.came: dict[str, dict | None] = {}
        self.order: list[str] = []
        i = 0
        for seed in self.seeds:  # 每个起点一轮 BFS：order 边走边长，i 是下一个要展开的
            if seed in self.came:
                continue
            self.came[seed] = None
            self.order.append(seed)
            while i < len(self.order):
                for r in self.routes.get(self.order[i], []):
                    if r["to"] not in self.came:
                        self.came[r["to"]] = r
                        self.order.append(r["to"])
                i += 1

    def root(self, m: str) -> str | None:
        """地区入口（见类说明）；城本身为 None。"""
        path = [m]
        while (r := self.came[path[-1]]) is not None:
            path.append(r["from"])
        path.reverse()
        last_town = max((i for i, x in enumerate(path) if x in self.town_ids), default=-1)
        return path[last_town + 1] if last_town + 1 < len(path) else None

    def group_name(self, root: str) -> str:
        return REGION_NAMES.get(root) or self.titles[root].removesuffix("一层").removesuffix("出入口").removesuffix("入口").removesuffix("大殿")


def regions(cat: dict, walk: Walk) -> list[dict]:
    """地区和它的地图（怪物图鉴按地区列怪，#1384）：只列刷怪的图，按从比奇走过去的先后排；
    城本身（城外的野地，如封魔谷的千年树妖、魔龙城的魔龙怪）各是一个地区，用城名；
    几个入口同名（魔龙东郊、西郊）算一个地区；没有刷怪图的地区（城里的店铺）不列。"""
    town_names = {t[0]: t[1] for t in walk.towns}
    with_monsters = {s["map"] for s in cat["spawns"]}
    out: dict[str, list[str]] = {}
    for m in walk.order:
        if m in with_monsters:
            name = town_names.get(m) or walk.group_name(walk.root(m))
            out.setdefault(name, []).append(m)
    return [{"name": name, "maps": ms} for name, ms in out.items()]


def pair(lo, hi) -> list[int]:
    return [int(lo or 0), int(hi or 0)]


def main() -> None:
    cat = load_catalog()
    maps = game_maps(cat)
    map_meta = {m["id"]: m for m in cat["maps"]}
    walk = Walk(cat, maps)

    items = []
    for it in cat["items"]:
        items.append({
            "id": it["Id"], "name": it["Name"], "mode": it["StdMode"], "shape": it["Shape"],
            "weight": it["Weight"], "ani": it["AniCount"], "source": it["Source"], "look": it["ImgIndex"],
            "dura": it["DuraMax"], "ac": pair(it["Ac"], it["AcMax"]), "mac": pair(it["Mac"], it["MacMax"]),
            "dc": pair(it["Dc"], it["DcMax"]), "mc": pair(it["Mc"], it["McMax"]), "sc": pair(it["Sc"], it["ScMax"]),
            "need": it["Need"], "needLevel": it["NeedLevel"], "price": it["Price"],
        })

    monsters = []
    for m in cat["monsters"]:
        table = action_table(m["RaceImg"], m["Appr"])
        monsters.append({
            "name": m["Name"], "race": m["Race"], "raceImg": m["RaceImg"], "appr": m["Appr"],
            "lib": monster_lib(m["Appr"]), "offset": monster_offset(m["Appr"]), "act": table,
            "level": m["Lvl"], "undead": m["Undead"], "exp": m["Exp"], "hp": m["HP"], "mp": m["MP"],
            "ac": [m["AC"], m["AC"]], "mac": [m["MAC"], m["MAC"]], "dc": [m["DC"], m["DCMAX"]], "mc": m["MC"], "sc": m["SC"],
            "speed": m["SPEED"], "hit": m["HIT"], "walkSpeed": m["WALK_SPD"], "walkStep": m["WalkStep"],
            "walkWait": m["WaLkWait"], "attackSpeed": m["ATTACK_SPD"], "coolEye": m["CoolEye"],
            "viewRange": m["ViewRange"],
        })

    drops = cat["drops"]
    display = cat["monster_display_names"]

    skills = [{
        "id": s["MagID"], "name": s["MagName"], "job": s["Job"], "effectType": s["EffectType"], "effect": s["Effect"],
        "spell": s["Spell"], "power": [s["Power"], s["MaxPower"]], "defSpell": s["DefSpell"],
        "defPower": [s["DefPower"], s["DefMaxPower"]], "needLevel": [s["NeedL1"], s["NeedL2"], s["NeedL3"]],
        "train": [s["L1Train"], s["L2Train"], s["L3Train"]], "delay": s["Delay"] * 10,
    } for s in cat["skills"]]

    in_maps = lambda r: r["map"] in maps
    game = {
        "maps": [{"id": i, "asset": a, "title": map_meta[i]["title"], "flags": map_meta[i]["flags"],
                  "width": map_meta[i]["width"], "height": map_meta[i]["height"]} for i, a in maps.items()],
        "routes": [r for r in fixed_routes(cat) if r["from"] in maps and r["to"] in maps],
        "guards": [g for g in cat["guards"] if in_maps(g)],
        "merchants": [m for m in cat["merchants"] if in_maps(m)],
        "minimaps": {m["map"]: m["image"] for m in cat["minimaps"] if m["map"] in maps},
        "items": items, "monsters": monsters, "drops": drops, "displayNames": display, "skills": skills,
        "exp": json.loads(EXP.read_text())["experience_to_next_level"],
        "monsterActions": ACT["tables"],
        "regions": regions(cat, walk),
    }
    out = OUT / "data"
    out.mkdir(parents=True, exist_ok=True)
    (out / "game.json").write_text(json.dumps(game, ensure_ascii=False, separators=(",", ":")))
    bump_version()
    print("game.json", (out / "game.json").stat().st_size, "bytes;",
          {k: len(v) for k, v in game.items() if isinstance(v, (list, dict))})


if __name__ == "__main__":
    main()

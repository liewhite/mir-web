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


# ---------------- 传送菜单（用户 11-23 #1139：任意地方直接传到城中心、打怪地图入口） ----------------

# 城中心：比奇是出生点（Scala 版 mir.world.Character 新人出生点），其余取城里商店、守卫中间（都核对过是可走格）
# 白日门、封魔谷、苍月岛数据表里没有路通过去（原版靠 NPC 传送），只能从这里进（#1144）
TOWNS = [
    ("0", "比奇省", 333, 272), ("3", "盟重省", 350, 340),
    ("11", "白日门", 178, 325), ("4", "封魔谷", 241, 230), ("5", "苍月岛", 140, 325),
    # 1.80 魔龙城（#1313，补充表 tools/data/v180-molong.json）：国服从盟重找 NPC 传过去，本服只从传送菜单进；落点是 GeeM2 StartPoint 的出生点
    ("6", "魔龙城", 124, 156),
]
# 不在任何城后面、也没有路进去的打怪地图：自成一个地区，落点取地图中间附近的可走格
ENTRIES = [("M001", 139, 140), ("T1341", 20, 21)]
# 幻境（#1317，补充表 tools/data/huanjing.json）：原版从盟重找老兵进一层（脚本 mapmove H001 73 67），本服只从传送菜单进；
# 每层都有随机位置的 boss，但用户 11-26 定传送到五层（见 BOSS_OK、DEEPEST）
ENTRIES.append(("H001", 73, 67))
# 地区名：按「出城后第一张图」起名；没列出的用那张图的标题去掉「一层/入口/大殿/出入口」
REGION_NAMES = {
    "D001": "骷髅洞", "1": "沃玛", "D401": "废矿", "D601": "地牢", "D701": "香石古墓",
    "0157": "祖玛寺庙", "D710": "石墓（猪洞）",
    "12": "丛林迷宫·赤月", "D2000": "封魔矿区·封魔殿", "B341": "封魔皇宫·姻缘",
    "H001": "幻境",
    # 魔龙东郊、西郊两条路合成一组（用户 11-26）
    "61": "魔龙", "62": "魔龙",
}
# 城市另在这个地区组的最前面再列一次（魔龙城放进「魔龙」组，用户 11-26）
TOWN_IN_GROUP = {"6": "魔龙"}
# 传送菜单不到 boss 层（用户 11-25 #1245/#1315）：刷这些怪的图、迷宫、以及只能穿过它们才到得了的更深的图都不列，剩下自己走。
# boss 名单读本服数值表 tables/monster-ranks.tsv 里档位为 boss 的怪（和服务端同一份；GameDataSpec 核对传送菜单里没有刷 boss 的图）。


def ranked_monsters(rank: str) -> set[str]:
    """数值表 monster-ranks.tsv 里某档位的怪名（# 开头是说明，第一行非说明的是列名）。"""
    lines = [l.rstrip("\r\n") for l in (ROOT / "tables" / "monster-ranks.tsv").read_text(encoding="utf-8").splitlines()]
    rows = [l.split("\t") for l in lines if l.strip() and not l.startswith("#")]
    head = [c.strip() for c in rows[0]]
    name, tier = head.index("怪名"), head.index("档位")
    return {r[name].strip() for r in rows[1:] if len(r) > tier and r[tier].strip() == rank}


BOSSES = ranked_monsters("boss")
# 迷宫（一个标题拆成很多张图、靠门互通的）：石墓阵 D716xx、祖玛阁 D506x
MAZE_TITLES = {"石墓阵", "祖玛阁"}
# 用户点名的最深一层：祖玛、牛魔到五层，赤月到抉择之地；这些图列，再往里的不列
DEEPEST = {"D505", "D2076", "D1004"}
# 魔龙：到魔龙谷为止，龙源血路、魔龙血域自己走（用户 11-26）；幻境到五层（用户 11-26）
DEEPEST |= {"64", "H005"}
# 传送菜单另加的落点（不按 DEEPEST 那套自动推）：组名 -> [(名字, 图, x, y)]，接在那组最后。
# 牛魔寺庙六层通大厅的门口（用户 11-29 #1440 要「直接传送到牛七层门口」：大厅刷人机，大家把大厅叫七层）：
# 门在 (255,255)/(255,256)，落点往左上 3 格的空地，走两步进门；六层本身没有 boss。
EXTRA_TELEPORTS = {"牛魔寺庙": [("牛魔寺庙大厅门口", "D2078", 253, 252)]}
# 刷 boss 也照列的图：幻境每层的 boss 是本服随机位置加的（#1317），不算 boss 层；用户点名传到五层
BOSS_OK = {"H002", "H003", "H004", "H005"}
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
# 刷怪点照本服改的地方：(图, 怪, 原 x, 原 y) -> (x, y, 半径)；只数、刷新时间不变
SPAWN_FIXES = {
    # 丛林迷宫鹰卫：原表中心 (175,250) 半径 175 = 全图随机，夹在 200 只蜘蛛里很难找；
    # 用户 11-28 #1403 定固定位置刷；11-28 02:43 在 #1406 改定刷在地图正中心。正中心 (175,250) 是障碍，
    # 取往上 4 格的 (175,246)：周围 5×5 格都能走，从白日门落点 (322,475) 走得到（约 300 步）
    ("12", "鹰卫", 175, 250): (175, 246, 2),
}
# 刷新时间（分钟）照本服改的怪：(图, 怪) -> 分钟，这张图里这种怪的刷怪点全改；boss 和精英怪另有 scala 的 Respawn 表封顶（#1471）
SPAWN_MINUTES = {
    # 鹰卫（丛林迷宫）、虎卫（虎卫堂）：数据表 60 分钟，用户 11-30 定改 15 分钟（#1451）
    ("12", "鹰卫"): 15,
    ("1002", "虎卫"): 15,
}


def fixed_spawns(cat: dict) -> list[dict]:
    """数据表的刷怪点，套上 SPAWN_FIXES 和 SPAWN_MINUTES；每条都得对上数据表里的刷怪点，对不上（数据表变了）就报错。"""
    def key(s: dict) -> tuple:
        return (s["map"], s["monster"], s["x"], s["y"])
    out = []
    for s in cat["spawns"]:
        if (fix := SPAWN_FIXES.get(key(s))) is not None:
            x, y, radius = fix
            s = s | {"x": x, "y": y, "radius": radius}
        if (minutes := SPAWN_MINUTES.get((s["map"], s["monster"]))) is not None:
            s = s | {"minutes": minutes}
        out.append(s)
    if missing := set(SPAWN_FIXES) - {key(s) for s in cat["spawns"]}:
        raise SystemExit(f"SPAWN_FIXES 对不上数据表的刷怪点：{sorted(missing)}")
    if missing := set(SPAWN_MINUTES) - {(s["map"], s["monster"]) for s in cat["spawns"]}:
        raise SystemExit(f"SPAWN_MINUTES 对不上数据表的刷怪点：{sorted(missing)}")
    return out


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
    传送菜单（teleports）和怪物图鉴的地区（regions）共用。"""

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


def teleports(cat: dict, walk: Walk) -> list[dict]:
    """传送目的地：城市一组；其余按地区（Walk）分组，每组是出城后第一张图（入口）和组里有怪的地图。
    落点 = 从比奇走过去时进这张图的传送点落点（BFS 先到的那条路），同名的只留最近的一张；
    ENTRIES 自己是地区入口，落点用表里给的。
    只列不穿过 boss 图、迷宫、DEEPEST 就走得到的图（城和 ENTRIES 本身总列：ENTRIES 没有路进去）。"""
    towns, town_ids, seeds, titles = walk.towns, walk.town_ids, walk.seeds, walk.titles
    routes, came, order = walk.routes, walk.came, walk.order
    with_monsters = {s["map"] for s in cat["spawns"]}
    boss_maps = {s["map"] for s in cat["spawns"] if s["monster"] in BOSSES} - town_ids - BOSS_OK
    blocked = boss_maps | {m for m in came if titles[m] in MAZE_TITLES}
    open_maps = set(seeds)  # 不穿过 blocked、DEEPEST 走得到的
    frontier = list(seeds)
    while frontier:
        m = frontier.pop()
        if m in DEEPEST and m not in town_ids:
            continue
        for r in routes.get(m, []):
            if r["to"] not in open_maps and r["to"] not in blocked:
                open_maps.add(r["to"])
                frontier.append(r["to"])

    def landing(m: str) -> tuple[int, int]:
        r = came[m]
        return seeds[m] if r is None else (r["tx"], r["ty"])

    out = [{"group": "城市", "name": name, "map": m, "x": x, "y": y} for m, name, x, y in towns]

    # 按组名归并：几个入口（如魔龙东郊、西郊）同名就合成一组，按从比奇走过去的先后排
    groups: dict[str, list[str]] = {}
    for m in order:
        root = None if m in town_ids else walk.root(m)
        if root and m in open_maps and (m == root or m in with_monsters):
            groups.setdefault(walk.group_name(root), []).append(m)
    town_by_group = {g: t for t, g in TOWN_IN_GROUP.items() if t in town_ids}
    for group, ms in groups.items():
        if not any(m in with_monsters for m in ms):
            continue  # 城里的店铺、房屋
        if (t := town_by_group.get(group)) is not None:
            out.append(next(o | {"group": group} for o in out if o["map"] == t and o["group"] == "城市"))
        seen: set[str] = set()
        for m in ms:
            if titles[m] in seen:
                continue
            seen.add(titles[m])
            x, y = landing(m)
            out.append({"group": group, "name": titles[m], "map": m, "x": x, "y": y})
        for name, m, x, y in EXTRA_TELEPORTS.get(group, []):
            out.append({"group": group, "name": name, "map": m, "x": x, "y": y})
    return out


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
        "spawns": [s for s in fixed_spawns(cat) if in_maps(s)],
        "guards": [g for g in cat["guards"] if in_maps(g)],
        "merchants": [m for m in cat["merchants"] if in_maps(m)],
        "minimaps": {m["map"]: m["image"] for m in cat["minimaps"] if m["map"] in maps},
        "items": items, "monsters": monsters, "drops": drops, "displayNames": display, "skills": skills,
        "exp": json.loads(EXP.read_text())["experience_to_next_level"],
        "monsterActions": ACT["tables"],
        "teleports": teleports(cat, walk),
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

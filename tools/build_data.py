"""把 Mir176 的 1.76 数据表编译成游戏用的 game.json（只留用得到的字段）。
怪物不进 game.json（#1540 起只在数值表 tables/monsters.tsv），这里只写怪物动作表和「画法、外观 → 动作表」的对照（tools/monact.json）。

用法：python3 build_data.py   输出 public/assets/data/game.json
"""
from __future__ import annotations

import json
from pathlib import Path

import outfile
from build_assets import OUT, game_maps
from catalog import load_catalog
from monsters import ACT

ROOT = Path(__file__).resolve().parent.parent


# 传送菜单 12-01 起是数值表 tables/teleports.tsv（#1532），图鉴栏目、安全区等地图规矩是 tables/maps.tsv（#1544），都不在 game.json；
# 原来这里从城里沿传送点走遍地图、给图鉴分地区（Walk、regions）的代码 #1544 删了。game.json 每张图在 maps.tsv 都要正好一行，加了地图要去表里加一行（sbt 测试会报缺哪张）。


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
# catalog.load_catalog 也从那张表读（怪物图库按它算）。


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


def shop_goods(cat: dict, maps: dict) -> list[dict]:
    """商店的货单（#1829）：按「地图 + 名字」对上 tables/npcs.tsv 里功能是商店的 NPC。
    对不上（改了店名/地图、删了店、图不在游戏里）就报错，不静默丢掉——丢了那家店就什么都不卖；
    真要不要某份货单，写进 SHOP_GOODS_DROPPED 并写理由（#1832）。"""
    shops = {(n["map"], n["name"]) for n in cat["npcs"] if n["service"] == "商店"}
    out, seen, orphan = [], set(), []
    for g in cat["shop_goods"]:
        key = (g["map"], g["name"])
        if key in seen:
            raise SystemExit(f"货单重复：图 {key[0]} 的「{key[1]}」")
        seen.add(key)
        if key in SHOP_GOODS_DROPPED:
            continue
        if key in shops and g["map"] in maps:
            out.append({"map": g["map"], "npc": g["name"], "goods": g["goods"]})
        else:
            why = "这张图不在游戏里" if g["map"] not in maps else "tables/npcs.tsv 里没有这家商店"
            orphan.append(f"图 {key[0]} 的「{key[1]}」（{why}）")
    if orphan:
        raise SystemExit("货单对不上商店（改 npcs.tsv 的店名/地图、或把这份货单写进 SHOP_GOODS_DROPPED 并写理由）：\n  "
                         + "\n  ".join(orphan))
    if unused := set(SHOP_GOODS_DROPPED) - seen:
        raise SystemExit(f"SHOP_GOODS_DROPPED 里有对不上任何货单的：{sorted(unused)}")
    return out


# 有意不要的货单：(地图, NPC 名) → 理由。现在没有（#1832）。
SHOP_GOODS_DROPPED: dict[tuple[str, str], str] = {}


def main() -> None:
    cat = load_catalog()
    maps = game_maps(cat)
    map_meta = {m["id"]: m for m in cat["maps"]}

    # 技能 #1763 起在数值表 tables/magic.tsv（游戏不再读 game.json 的 skills）

    in_maps = lambda r: r["map"] in maps
    game = {
        "maps": [{"id": i, "asset": a, "title": map_meta[i]["title"], "flags": map_meta[i]["flags"],
                  "width": map_meta[i]["width"], "height": map_meta[i]["height"]} for i, a in maps.items()],
        "routes": [r for r in fixed_routes(cat) if r["from"] in maps and r["to"] in maps],
        "guards": [g for g in cat["guards"] if in_maps(g)],
        "shops": shop_goods(cat, maps),
        "minimaps": {m["map"]: m["image"] for m in cat["minimaps"] if m["map"] in maps},
        "monsterActions": ACT["tables"],
        "monsterActs": {"byRaceImg": ACT["race"], "race50": ACT["race50"], "race50Default": ACT["race50_default"]},
    }
    out = OUT / "data"
    out.mkdir(parents=True, exist_ok=True)
    wrote = outfile.write_text(out / "game.json", json.dumps(game, ensure_ascii=False, separators=(",", ":")))
    print("game.json" if wrote else "game.json 没变（没重写）", (out / "game.json").stat().st_size, "bytes;",
          {k: len(v) for k, v in game.items() if isinstance(v, (list, dict))})


if __name__ == "__main__":
    main()

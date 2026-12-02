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
EXP = ROOT / "ref/Mir176/content/level-experience.json"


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


def main() -> None:
    cat = load_catalog()
    maps = game_maps(cat)
    map_meta = {m["id"]: m for m in cat["maps"]}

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
        "skills": skills,
        "exp": json.loads(EXP.read_text())["experience_to_next_level"],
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

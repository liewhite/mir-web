"""生成幻境一层～十层的补充表 tools/data/huanjing.json（#1317，结果进仓库，改了重跑）。

幻境（2004 年 4 月加入，1.76 数据表里没有）的 10 张地图在 1.80 官方客户端里是 H001～H010，
逐字节等于下面 LAYERS 里的旧图，所以 asset 直接指向旧图，不加素材。
- 门：GitHub dreamHeroK/Mir200 的 Envir/MapInfo.txt（和 2004 年攻略、旧图楼梯口对得上），抄在 ROUTES。
  七层去八层原版要穿过「幻境迷宫」，迷宫地图和走法找不到原版数据（用户 11-25 定：迷宫要做就和原版一样），
  这里照那份 MapInfo 直接通八层；三层去四层原版找幻境向导对话、六层去七层原版踩石墓尸王的坑，都做成普通的门。
  六层那扇门地上没画东西，在门上补画尸王钻出来的坑（LOOKS，#1322）。
- 刷怪：没有原版刷怪表（用户 11-26 认可的做法，#1245/#1317）：当初沿用旧图原来的刷怪点（位置、范围、数量、间隔），
  怪换成攻略里那层的怪；小 boss（攻略写的）和每层另加的 2 个 boss 刷在整张图随机位置。数值、爆率都用数据表里同名怪的。
  #1528 起刷怪点写在数值表 tables/spawns.tsv（唯一来源），这个脚本不再生成。
- 不做双倍经验/爆率（用户 11-26）。入口在传送菜单（tables/teleports.tsv），一层出口回盟重。
- 十层另刷 1.80 的魔龙教主和本服加的暗之魔龙教主（用户 11-26，#1329）、暗之赤月恶魔（用户 11-26，#1331），还另刷少量高级魔龙怪和一些普通魔龙怪（#1330）。
  这两只本服加的怪 #1540 起只在数值表 tables/monsters.tsv（来历写在表的备注列），这里不再生成怪。

用法：uv run --no-project --with numpy python import_huanjing.py
"""
from __future__ import annotations

import json

from catalog import CATALOG, EXTRA_DIR, map_file
from wemade import MapFile


# 编号、标题、用的旧图。各层刷什么怪（当初沿用旧图刷怪点换成攻略里那层的怪，小 boss 和每层另加的 boss 刷整图随机位置；
# 十层另刷魔龙教主、暗之魔龙教主 #1329，暗之赤月恶魔 #1331，少量魔龙怪 #1330）#1528 起写在 tables/spawns.tsv。
LAYERS = [
    ("H001", "幻境一层", "E602"), ("H002", "幻境二层", "D711"), ("H003", "幻境三层", "D024"), ("H004", "幻境四层", "D606"),
    ("H005", "幻境五层", "D2053"), ("H006", "幻境六层", "D717"), ("H007", "幻境七层", "D505"), ("H008", "幻境八层", "D2013"),
    ("H009", "幻境九层", "D10031"), ("H010", "幻境十层", "D2073"),
]
# 地图标记：照那份 MapInfo（不能回城），断线重连回盟重
FLAGS = "NORECALL NORECONNECT(3)"
# (图, x, y) -> (去的图, x, y)；dreamHeroK/Mir200 MapInfo 原样，另加：一层出口回盟重（旧图那扇门的位置），
# 八层回七层（MapInfo 没写，用封魔殿原来回炼狱回廊的门）
ROUTES = [
    ("H001", 72, 65, "3", 350, 340),
    ("H001", 10, 9, "H002", 205, 198), ("H002", 205, 197, "H001", 11, 10),
    ("H002", 364, 229, "H003", 16, 19), ("H003", 16, 18, "H002", 363, 230),
    ("H003", 88, 81, "H004", 9, 27), ("H004", 9, 25, "H003", 87, 81),
    ("H004", 193, 124, "H005", 193, 279), ("H005", 193, 280, "H004", 192, 123),
    ("H005", 36, 225, "H006", 26, 74), ("H006", 25, 75, "H005", 38, 227),
    ("H006", 83, 25, "H007", 161, 172), ("H007", 5, 102, "H006", 26, 74),
    ("H007", 123, 10, "H008", 79, 80), ("H008", 82, 83, "H007", 122, 11),
    ("H008", 21, 25, "H009", 289, 150), ("H009", 290, 151, "H008", 22, 25),
    ("H009", 149, 103, "H010", 155, 157), ("H010", 155, 156, "H009", 151, 105),
]
# 门那格补画的样子（地图里没画门的，取值见 scala mir.data.GateLook）：(图, x, y) -> 样子
LOOKS = {("H006", 83, 25): "zombie-pit"}


def main() -> None:
    cat = json.loads(CATALOG.read_text())
    titles = {m["id"]: m for m in cat["maps"]}
    files = {h: MapFile.load(map_file(old)) for h, _, old in LAYERS} | {"3": MapFile.load(map_file("3"))}

    def walkable(m: str, x: int, y: int) -> bool:
        f = files[m]
        return 0 <= x < f.width and 0 <= y < f.height and bool(f.walkable[x, y])

    maps, minimaps = [], []
    old_minimap = {m["map"]: m["image"] for m in cat["minimaps"]}
    for h, title, old in LAYERS:
        w, ht = titles[old]["width"], titles[old]["height"]
        maps.append({"id": h, "asset": old, "title": title, "flags": FLAGS, "width": w, "height": ht})
        if old in old_minimap:
            minimaps.append({"map": h, "image": old_minimap[old]})

    routes = []
    for a, x, y, b, tx, ty in ROUTES:
        if not walkable(a, x, y) or not walkable(b, tx, ty):
            raise SystemExit(f"门不对：{a} {x},{y} -> {b} {tx},{ty}")
        look = {"look": LOOKS[(a, x, y)]} if (a, x, y) in LOOKS else {}
        routes.append({"from": a, "x": x, "y": y, "to": b, "tx": tx, "ty": ty} | look)
    if stray := set(LOOKS) - {(a, x, y) for a, x, y, *_ in ROUTES}:
        raise SystemExit(f"LOOKS 对不上门：{sorted(stray)}")

    out = {
        "_说明": "幻境一层～十层（#1317），由 tools/import_huanjing.py 生成，格式同 ref/Mir176 catalog.json，见 tools/catalog.py",
        "maps": maps, "routes": routes, "minimaps": minimaps,
    }
    EXTRA_DIR.mkdir(exist_ok=True)
    (EXTRA_DIR / "huanjing.json").write_text(json.dumps(out, ensure_ascii=False, indent=1) + "\n")
    print(f"地图 {len(maps)}、门 {len(routes)}、小地图 {len(minimaps)}")


if __name__ == "__main__":
    main()

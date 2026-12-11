"""生成群魔大厅的补充表 tools/data/qunmo.json（#1929，结果进仓库，改了重跑）。

用户 12-11 定（#1929）：
- 地图：新的一张「群魔大厅」（编号 QM01），用祖玛六层大厅的地图文件 D5071（50×50 开阔大厅）；原来那张祖玛六层大厅不动。
  标记只留素材原有的 DAY，去掉 NORECALL：回城卷要能用（用户定），随机传送也不限。
- 入口：传送菜单直达（tables/teleports.tsv「群魔大厅」那行，落点 8,10 = 原版从祖玛阁进六层大厅的落点）。
- 出口：大厅里画着的两处楼梯（原版去祖玛阁、去祖玛教主之家的门）都回盟重省城里（maps.tsv 盟重「城」那一点）。
- 怪：只放祖玛级以上 boss 各 2 只、10 分钟刷新，刷怪点在 tables/spawns.tsv，爆率在 tables/drops.tsv（沿用各自老家）。

用法：cd tools && uv run --no-project --with numpy python import_qunmo.py
"""
from __future__ import annotations

import json

from catalog import CATALOG, EXTRA_DIR, map_file
from wemade import MapFile

MAP_ID, ASSET, TITLE = "QM01", "D5071", "群魔大厅"
FLAGS = "DAY"  # 素材原有 NORECALL DAY，去掉 NORECALL（回城卷要能用）
TOWN = ("3", 330, 330)  # 盟重省城里那一点（maps.tsv「城」列）
# (图, x, y) -> (去的图, x, y)：大厅西北、东南两处楼梯
ROUTES = [(MAP_ID, 7, 9, *TOWN), (MAP_ID, 39, 43, *TOWN)]


def main() -> None:
    cat = json.loads(CATALOG.read_text())
    src = next(m for m in cat["maps"] if m["id"] == ASSET)
    w, h = src["width"], src["height"]
    files = {MAP_ID: MapFile.load(map_file(ASSET)), "3": MapFile.load(map_file("3"))}

    def walkable(m: str, x: int, y: int) -> bool:
        f = files[m]
        return 0 <= x < f.width and 0 <= y < f.height and bool(f.walkable[x, y])

    routes = []
    for a, x, y, b, tx, ty in ROUTES:
        if not walkable(a, x, y) or not walkable(b, tx, ty):
            raise SystemExit(f"门不对：{a} {x},{y} -> {b} {tx},{ty}")
        routes.append({"from": a, "x": x, "y": y, "to": b, "tx": tx, "ty": ty})

    minimap = [{"map": MAP_ID, "image": m["image"]} for m in cat["minimaps"] if m["map"] == ASSET]
    out = {
        "_说明": "群魔大厅（#1929），由 tools/import_qunmo.py 生成，格式同 ref/Mir176 catalog.json，见 tools/catalog.py",
        "maps": [{"id": MAP_ID, "asset": ASSET, "title": TITLE, "flags": FLAGS, "width": w, "height": h}],
        "routes": routes, "minimaps": minimap,
    }
    EXTRA_DIR.mkdir(exist_ok=True)
    (EXTRA_DIR / "qunmo.json").write_text(json.dumps(out, ensure_ascii=False, indent=1) + "\n")
    print(f"门 {len(routes)}")


if __name__ == "__main__":
    main()

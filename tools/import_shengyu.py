"""生成圣域的补充表 tools/data/shengyu.json（#1332，结果进仓库，改了重跑）。

用户 11-26 定（#1332，「按你推荐的做」）：
- 地图：新的一张「圣域」（编号 SY01），用桃源之门的地图文件 R001（1.76 素材已有）；原来那张桃源之门不动。
  入口：幻境十层右下角小房间里画着的楼梯（旧图牛魔寺庙三层去更深一层的门，幻境里没用上）→ 圣域正中间；
  出口：圣域西边画着的门（旧图桃源之门去困惑殿堂的门）→ 十层楼梯旁。原版要声望、限时 1 小时，都不做；
  和幻境一样不能回城、不进传送菜单。
- 怪：原版圣域掉落表（17173 2005-04-09「勋章暴率的一些看法」）里的「圣域××」，外观和打法照搬 1.76 同名
  或相近的怪，按原版表分 4 档，数值按档统一；四档算 boss。原版的冥狼、神鹰 1.76 没有像样的外观，不做。
  #1540 起这 33 种怪只在数值表 tables/monsters.tsv（借谁的外观、哪一档写在备注列），这里不再生成怪；
  刷怪点（全部刷整张图随机位置）#1528 起在 tables/spawns.tsv。
- 勋章：荣誉勋章 11~45 号（GeeM2 StdItems：StdMode 30、图标 393、要 28 级），十位是档次、个位是属性
  （1 防御、2 魔防、3 攻击、4 魔法、5 道术）；数值是原版的两倍（MEDAL_SPAN）。戴在原版状态窗的照明物格
  （本服叫「勋章」格，EquipSlot.Medal）。
- 爆率：每种怪掉原版表里那个号的勋章（原版 1/100～1/500 ×20），另掉金币和药（同魔龙怪的消耗品，不掉祝福油、战神油：本服没有幸运）；
  #1520 起实际掉率只在 tables/drops.tsv，这里不再生成。

用法：uv run --no-project --with numpy python import_shengyu.py
"""
from __future__ import annotations

import json

from catalog import CATALOG, EXTRA_DIR, map_file
from wemade import MapFile

MAP_ID, ASSET, TITLE = "SY01", "R001", "圣域"
FLAGS = "NORECALL NORECONNECT(3)"  # 同幻境：不能回城，断线重连回盟重
CENTER = (100, 99)  # 落点：原版石墓七层去桃源之门的落点（地图正中）
# (图, x, y) -> (去的图, x, y)：十层右下角楼梯两格（GeeM2 mapinfo 里 D2073 371,377 / 371,376 两格都是门）、圣域西边的门
ROUTES = [
    ("H010", 371, 377, MAP_ID, *CENTER), ("H010", 371, 376, MAP_ID, *CENTER),
    (MAP_ID, 55, 94, "H010", 370, 376),
]

# 勋章：十位档次 -> 属性上下限（原版 0-1、0-2、1-2、1-3 的两倍，用户 11-26 认可）；个位 -> 加在物品表哪一栏
MEDAL_SPAN = {1: (0, 2), 2: (0, 4), 3: (2, 4), 4: (2, 6)}
MEDAL_STAT = {1: ("Ac", "AcMax"), 2: ("Mac", "MacMax"), 3: ("Dc", "DcMax"), 4: ("Mc", "McMax"), 5: ("Sc", "ScMax")}
MEDAL_ID0 = 2100  # 物品编号（1.80 新装备用到 2041）
MEDAL_LOOK = 393  # 1.76 Items 图库的金色奖牌

def medal_name(no: int) -> str:
    return f"荣誉勋章{no}号"


def medals() -> list[dict]:
    out = []
    for k, (tier, kind) in enumerate((t, s) for t in MEDAL_SPAN for s in MEDAL_STAT):
        lo, hi = MEDAL_SPAN[tier]
        stats = {c: 0 for pair in MEDAL_STAT.values() for c in pair}
        stats |= dict(zip(MEDAL_STAT[kind], (lo, hi)))
        out.append({"Id": MEDAL_ID0 + k, "Name": medal_name(tier * 10 + kind), "StdMode": 30, "Shape": 0,
                    "Weight": 1, "AniCount": 0, "Source": 0, "Reserved": 0, "ImgIndex": MEDAL_LOOK,
                    "DuraMax": 50000, **stats, "Need": 0, "NeedLevel": 28, "Price": 1000, "Stock": 5})
    return out


def main() -> None:
    cat = json.loads(CATALOG.read_text())
    src = next(m for m in cat["maps"] if m["id"] == ASSET)
    w, h = src["width"], src["height"]
    files = {MAP_ID: MapFile.load(map_file(ASSET)), "H010": MapFile.load(map_file("D2073"))}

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
        "_说明": "圣域（#1332），由 tools/import_shengyu.py 生成，格式同 ref/Mir176 catalog.json，见 tools/catalog.py",
        "maps": [{"id": MAP_ID, "asset": ASSET, "title": TITLE, "flags": FLAGS, "width": w, "height": h}],
        "routes": routes, "minimaps": minimap,
        "items": medals(),
    }
    EXTRA_DIR.mkdir(exist_ok=True)
    (EXTRA_DIR / "shengyu.json").write_text(json.dumps(out, ensure_ascii=False, indent=1) + "\n")
    print(f"勋章 {len(out['items'])} 种、门 {len(routes)}")


if __name__ == "__main__":
    main()

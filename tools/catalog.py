"""游戏数据的来源：1.76 数据表（ref/Mir176 catalog.json，不进仓库）+ 仓库里的补充表（tools/data/*.json）。

补充表是 1.76 数据表之外加的地图、门、商人（如 1.80 魔龙系列，#1313），格式和 catalog.json 一样，按键合并：
- 列表（maps、routes、guards、minimaps、shop_goods）接在后面；
地图条目的 asset 是地图文件名（不带 .map），在 MAP_DIRS 里按顺序找，可以指向 1.76 已有的地图文件
（内容相同的地图共用素材）；没写 sha256 的按文件现算。同名的地图编号重复就报错。
物品（#1541）只在数值表 tables/items.tsv（游戏服直接读它，game.json 里没有物品），catalog.json 里的物品不用；补充表里写 items 会报错。
怪物（#1540）只在数值表 tables/monsters.tsv（游戏服直接读它，game.json 里没有怪），catalog.json 里的怪和原版爆率都不用；
load_catalog 把表里的怪读进 cat["monsters"]（名字、外观、画法、等级），给素材导出（按外观导图库）这些地方用。补充表里写 monsters 会报错。
刷怪点（spawns）同理：#1528 起唯一来源是数值表 tables/spawns.tsv，load_catalog 把它读进 cat["spawns"]（map、x、y、monster、radius、count、minutes），
给怪物图库这些按刷怪点算的地方用。爆率只在 tables/drops.tsv（#1520），补充表里写 drops 会报错。
NPC（#1829）只在数值表 tables/npcs.tsv（位置、外观、功能、收购种类、开场白），补充表里写 merchants 会报错；
商店的货单仍在游戏数据里：1.76 数据表 merchants 的 goods 加上补充表的 shop_goods（{map, name, goods}），build_data.py 按「地图 + 名字」对上 npcs.tsv 的商店。
"""
from __future__ import annotations

import hashlib
import json
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
CATALOG = ROOT / "ref/Mir176/content/catalog.json"
SPAWNS = ROOT / "tables/spawns.tsv"
NPCS = ROOT / "tables/npcs.tsv"
MONSTERS = ROOT / "tables/monsters.tsv"
EXTRA_DIR = Path(__file__).resolve().parent / "data"
# 地图文件：1.76 客户端素材，1.80 官方客户端镜像 qigedashen/mir2-1.80-mirror 的 Map，卧龙山庄 hero1.map（私服包 SD180mir2，#1569）（只放本机，不进仓库）
MAP_DIRS = [ROOT / "raw/m176/Map", ROOT / "raw/c180/Map", ROOT / "raw/hero"]

_UNIQUE = {"maps": "id"}
# 不再从补充表来的键 -> 现在写在哪（#1528、#1520、#1540、#1541）
_MOVED = {"spawns": "tables/spawns.tsv（#1528）", "drops": "tables/drops.tsv（#1520）", "drops_append": "tables/drops.tsv（#1520）",
          "monsters": "tables/monsters.tsv（#1540）", "monster_display_names": "tables/monsters.tsv 的显示名列（#1540）",
          "items": "tables/items.tsv（#1541）", "merchants": "tables/npcs.tsv（#1829；货单写 shop_goods）"}


def map_file(asset: str) -> Path | None:
    """地图文件路径；本机没有就 None。"""
    for d in MAP_DIRS:
        p = d / f"{asset}.map"
        if p.exists():
            return p
    return None


def read_table(path: Path) -> list[dict]:
    """数值表（tables/*.tsv）的数据行：# 开头的行和空行跳过，第一行是列名，返回 列名 -> 格子 的字典列表。"""
    rows: list[dict] = []
    header: list[str] | None = None
    for line in path.read_text(encoding="utf-8").split("\n"):
        if not line.strip() or line.strip().startswith("#"):
            continue
        cells = [c.strip() for c in line.split("\t")]
        if header is None:
            header = cells
            continue
        rows.append(dict(zip(header, cells)))
    return rows


def load_monsters() -> list[dict]:
    """数值表 tables/monsters.tsv 的怪（只取素材管线要用的几列，键名同数据表：Name、Appr、RaceImg、Lvl）。"""
    return [{"Name": r["怪名"], "Appr": int(r["外观"]), "RaceImg": int(r["画法"]), "Lvl": int(r["等级"])} for r in read_table(MONSTERS)]


def load_spawns() -> list[dict]:
    """数值表 tables/spawns.tsv 的刷怪点（格式见表头）。"""
    rows: list[dict] = []
    for r in read_table(SPAWNS):
        rows.append({"map": r["地图"], "x": int(r["X"]), "y": int(r["Y"]), "monster": r["怪名"],
                     "radius": int(r["范围"]), "count": int(r["数量"]), "minutes": int(r["刷新分钟"])})
    return rows


def load_npcs() -> list[dict]:
    """数值表 tables/npcs.tsv 的 NPC（只取管线要用的：map、name、功能）。"""
    return [{"map": r["地图"], "name": r["名字"], "service": r["功能"]} for r in read_table(NPCS)]


def _merge(cat: dict, extra: dict, source: str) -> None:
    for key, val in extra.items():
        if key.startswith("_"):
            continue  # 说明
        if key in _MOVED:
            raise SystemExit(f"{source}: {key} 写在 {_MOVED[key]}，补充表里不再写")
        if isinstance(val, list):
            have = cat.setdefault(key, [])
            if key in _UNIQUE:
                k = _UNIQUE[key]
                dup = {e[k] for e in have} & {e[k] for e in val}
                if dup:
                    raise SystemExit(f"{source}: {key} 和已有的重名：{sorted(dup)}")
            have.extend(val)
        elif isinstance(val, dict):
            dup = set(cat.setdefault(key, {})) & set(val)
            if dup:
                raise SystemExit(f"{source}: {key} 和已有的重名：{sorted(dup)}")
            cat[key].update(val)
        else:
            raise SystemExit(f"{source}: 不认识的键 {key}")


def load_catalog() -> dict:
    cat = json.loads(CATALOG.read_text())
    for key in ("monsters", "monster_display_names", "drops"):
        cat.pop(key, None)  # 原版数据表里的怪、显示名、爆率不用（见上）
    # 原版数据表的商人只留货单（NPC 本身在 npcs.tsv，见上）
    cat["shop_goods"] = [{"map": m["map"], "name": m["name"], "goods": m["goods"]} for m in cat.pop("merchants") if m["goods"]]
    for f in sorted(EXTRA_DIR.glob("*.json")):
        _merge(cat, json.loads(f.read_text()), f.name)
    cat["monsters"] = load_monsters()
    cat["spawns"] = load_spawns()
    cat["npcs"] = load_npcs()
    for m in cat["maps"]:
        if "sha256" not in m and (p := map_file(m["asset"])) is not None:
            m["sha256"] = hashlib.sha256(p.read_bytes()).hexdigest()
    return cat

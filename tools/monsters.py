"""怪物外观：图库、动作表（素材导出用）。照原版客户端 Actor.pas 的 aGetMonImg / GetRaceByPM；
起始帧 GetOffset 和游戏里用的动作表选法在 scala mir.data.MonsterLook / MonsterActs（#1540 起 game.json 不再带每只怪的图库、帧）。"""
from __future__ import annotations

import json
from pathlib import Path

ACT = json.loads((Path(__file__).parent / "monact.json").read_text())


def monster_lib(appr: int) -> str:
    """外观 → 图库（游戏里同一条规则在 scala mir.data.MonsterLook.lib）：800–809 是火龙神殿的 Dragon 图库（原版 aGetMonImg 80，#1759）。"""
    if appr // 10 == 80:
        return "dragon"
    return f"mon{appr // 10 + 1}"


def action_table(race_img: int, appr: int) -> str | None:
    if race_img == 50:
        return ACT["race50"].get(str(appr), ACT["race50_default"])
    return ACT["race"].get(str(race_img))


def monster_libs(catalog: dict, maps: list[str]) -> set[str]:
    """这些地图上会出现的怪物用到的图库。整库导出：特殊怪的攻击特效（闪电、毒气、钻地等）
    也在同一个图库里、不在动作表范围内，按帧挑容易漏。"""
    names = {s["monster"] for s in catalog["spawns"] if s["map"] in maps}
    names |= {g["monster"] for g in catalog["guards"] if g["map"] in maps}
    names |= {"变异骷髅", "神兽", "神兽1", "白虎", "骷髅", "卫士", "弓箭守卫", "带刀护卫"}  # 召唤物、守卫
    names |= {"蝙蝠", "爆裂蜘蛛"}  # 怪物召唤的小怪（角蝇、幻影蜘蛛；scala 的 mir.data.Behavior）
    by_name = {m["Name"]: m for m in catalog["monsters"]}
    libs: set[str] = set()
    for n in sorted(names):
        m = by_name.get(n)
        if m is None:
            continue
        if action_table(m["RaceImg"], m["Appr"]) is None:
            print("无动作表:", n, m["RaceImg"], m["Appr"])
            continue
        libs.add(monster_lib(m["Appr"]))
    return libs

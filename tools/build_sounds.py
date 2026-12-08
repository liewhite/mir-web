"""原版音效（Wav/sound.lst 编号 → wav）转成网页用的 AAC（.m4a，Safari/Chrome 都能播）。

输出 public/assets/sound/<编号>.m4a、bgm_<名>.m4a、index.json（有哪些编号）。
"""
from __future__ import annotations

import json
import re
import subprocess
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

import outfile
from build_assets import OUT

ROOT = Path(__file__).resolve().parent.parent
WAV = ROOT / "raw/m176/Wav"
DST = OUT / "sound"
BGM = {"field": "Field2.wav", "intro": "log-in-long2.wav"}
# sound.lst 里没有、原版客户端在代码里直接用的 wav（#1763，GxxM2 SoundUtil.pas sf_hit_ZRJF_*/sf_hit_Lxhy_*），
# 放在「10000 + 技能编号×10 + 段」的空位上：逐日剑法 56 男 0、女 3，流星火雨 58 起手 0、砸地 3。
EXTRA = {10560: "M56-0.wav", 10563: "M56-3.wav", 10580: "M58-0.wav", 10583: "M58-3.wav"}


def entries() -> dict[int, Path]:
    files = {p.name.lower(): p for p in WAV.iterdir()}
    out: dict[int, Path] = {}
    for line in (WAV / "sound.lst").read_bytes().decode("gbk", "replace").splitlines():
        m = re.match(r"\s*(\d+)\s*:\s*(\S+)", line)
        if not m:
            continue
        name = m.group(2).replace("\\", "/").split("/")[-1].lower()
        if name in files:
            out[int(m.group(1))] = files[name]
    if clash := set(EXTRA) & set(out):
        raise SystemExit(f"EXTRA 的编号和 sound.lst 撞了：{sorted(clash)}")
    out.update({k: files[v.lower()] for k, v in EXTRA.items()})
    return out


def convert(src: Path, dst: Path, bitrate: str) -> bool:
    if dst.exists() and dst.stat().st_mtime >= src.stat().st_mtime:
        return True
    r = subprocess.run(
        ["ffmpeg", "-loglevel", "error", "-y", "-i", str(src), "-ac", "1", "-c:a", "aac", "-b:a", bitrate, str(dst)],
        capture_output=True,
    )
    return r.returncode == 0


def main() -> None:
    DST.mkdir(parents=True, exist_ok=True)
    es = entries()
    with ThreadPoolExecutor(8) as ex:
        ok = list(ex.map(lambda kv: (kv[0], convert(kv[1], DST / f"{kv[0]}.m4a", "48k")), es.items()))
        bgm = list(ex.map(lambda kv: (kv[0], convert(WAV / kv[1], DST / f"bgm_{kv[0]}.m4a", "64k")), BGM.items()))
    ids = sorted(i for i, good in ok if good)
    outfile.write_text(DST / "index.json", json.dumps({"ids": ids, "bgm": [k for k, good in bgm if good]}))
    print(f"sounds {len(ids)}/{len(es)}, bgm {bgm}")


if __name__ == "__main__":
    main()

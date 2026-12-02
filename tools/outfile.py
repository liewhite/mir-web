"""素材产物只在内容变了才写（#1595）。

服务端按「文件名 + 大小 + 修改时刻」给每个素材目录算版本（AssetVersion.scala），部署用 rsync -a 把修改时刻带上服务器。
管线重跑时哪怕字节一样，重写一遍也会改掉修改时刻，那个目录的版本就变了，所有玩家的浏览器缓存作废、整目录重下
（12-03 一次重跑改了 3894 个文件、约 230MB，5Mbps 出网顶满十几分钟）。所以管线写文件一律经这里：先在内存里生成，
和磁盘上的旧文件比字节，一样就不动。
"""
from __future__ import annotations

import io
import os
from pathlib import Path


def write_bytes(path: Path, data: bytes) -> bool:
    """内容和已有文件一样就不写（保留原修改时刻）；返回是否写了。写临时文件再改名，中途失败不留半个文件。"""
    try:
        if path.stat().st_size == len(data) and path.read_bytes() == data:
            return False
    except FileNotFoundError:
        pass
    tmp = path.with_name(f".{path.name}.tmp{os.getpid()}")
    tmp.write_bytes(data)
    tmp.replace(path)
    return True


def write_text(path: Path, text: str) -> bool:
    return write_bytes(path, text.encode("utf-8"))


def save_image(im, path: Path, **params) -> bool:
    """PIL 图片按文件后缀的格式编码后经 write_bytes 写。"""
    buf = io.BytesIO()
    im.save(buf, format=path.suffix.lstrip(".").upper(), **params)
    return write_bytes(path, buf.getvalue())

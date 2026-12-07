package mir.core

import zio.json.*

/** 枚举的 JSON 编码：协议里按名字（可读、改顺序不坏），数据表里按原版数字编号。 */
object EnumCodec:
  def byName[E](values: Array[E], name: E => String): JsonCodec[E] =
    val m = values.map(e => name(e) -> e).toMap
    JsonCodec.string.transformOrFail(s => m.get(s).toRight(s"未知取值：$s"), name)

  /**
   * 按名字读，读到不认识的名字取 fallback（存档里的设置用：回滚到旧版时，新版加的取值不让整份存档解不开，#1737）。
   * 只用在「读错了取默认无害」的地方；协议、数据表仍用 byName 报错。
   */
  def byNameOr[E](values: Array[E], name: E => String, fallback: E): JsonDecoder[E] =
    val m = values.map(e => name(e) -> e).toMap
    JsonDecoder.string.map(s => m.getOrElse(s, fallback))

  def byCode[E](values: Array[E], code: E => Int): JsonCodec[E] =
    val m = values.map(e => code(e) -> e).toMap
    JsonCodec.int.transformOrFail(n => m.get(n).toRight(s"未知编号：$n"), code)

  def fieldByName[E](values: Array[E], name: E => String): (JsonFieldEncoder[E], JsonFieldDecoder[E]) =
    val m = values.map(e => name(e) -> e).toMap
    (
      JsonFieldEncoder.string.contramap(name),
      JsonFieldDecoder.string.mapOrFail(s => m.get(s).toRight(s"未知取值：$s"))
    )

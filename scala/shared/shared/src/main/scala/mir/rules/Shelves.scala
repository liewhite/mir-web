package mir.rules

import mir.model.Shelf
import mir.tuning.{StorageParams, Tuning}

/**
 * 仓库分页的规矩（#1961，数在 storage.tsv）：最多几页（连默认页）、自建页名字最多几个字、名字不能空也不能和别的页重名。
 * 服务端判定（mir.world.PlayerOps.shelve）和客户端当场提示（仓库窗）用同一套。
 */
object Shelves:
  private def t = Tuning.current.storage

  /** 最多几页（连默认页） */
  def max: Int = t(StorageParams.storageShelvesMax)

  /** 自建页名字最多几个字 */
  def nameMax: Int = t(StorageParams.storageShelfNameMax)

  /** 已有 names 这些页（连默认页）时还能不能再建一页；不能给原因 */
  def addRefusal(names: List[String]): Option[String] =
    Option.when(names.size >= max)(s"仓库最多 $max 页")

  /**
   * 给一页起名（新建或改名）：去掉首尾空白后的名字，或不行的原因。others：别的页的名字（改名时不含自己现在的名字）。
   * 按字（码点）数，表情符号也算一个字。控制字符、零宽和格式类字符（看不见、会让两页看着同名）不许（#1968）。
   */
  def name(raw: String, others: List[String]): Either[String, String] =
    val n = raw.trim
    if n.isEmpty then Left("页名不能是空的")
    else if codePoints(n).exists(invisible) then Left("页名里有看不见的字符")
    else if n.codePointCount(0, n.length) > nameMax then Left(s"页名最多 $nameMax 个字")
    else if n == Shelf.Default || others.contains(n) then Left(s"已经有叫「$n」的页了")
    else Right(n)

  /** 逐个码点（Scala.js 没有 String.codePoints 的流） */
  private def codePoints(s: String): Iterator[Int] =
    Iterator.unfold(0)(i => Option.when(i < s.length)(s.codePointAt(i)).map(c => (c, i + Character.charCount(c))))

  /** 看不见的字：控制字符、格式类（零宽空格、方向符等）、行/段分隔符、代理对残片、私用区、未分配 */
  private def invisible(cp: Int): Boolean = Character.getType(cp) match
    case Character.CONTROL | Character.FORMAT | Character.LINE_SEPARATOR | Character.PARAGRAPH_SEPARATOR | Character.SURROGATE |
        Character.PRIVATE_USE | Character.UNASSIGNED => true
    case _ => false

  /** 能不能改名、删除这一页：默认页不行 */
  def fixedRefusal(name: String): Option[String] =
    Option.when(name == Shelf.Default)(s"「${Shelf.Default}」页不能改名、删除")

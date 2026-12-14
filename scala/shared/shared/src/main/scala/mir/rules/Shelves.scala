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
   * 按字（码点）数，表情符号也算一个字。
   */
  def name(raw: String, others: List[String]): Either[String, String] =
    val n = raw.trim
    if n.isEmpty then Left("页名不能是空的")
    else if n.codePointCount(0, n.length) > nameMax then Left(s"页名最多 $nameMax 个字")
    else if n == Shelf.Default || others.contains(n) then Left(s"已经有叫「$n」的页了")
    else Right(n)

  /** 能不能改名、删除这一页：默认页不行 */
  def fixedRefusal(name: String): Option[String] =
    Option.when(name == Shelf.Default)(s"「${Shelf.Default}」页不能改名、删除")

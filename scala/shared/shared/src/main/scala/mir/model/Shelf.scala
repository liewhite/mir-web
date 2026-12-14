package mir.model

import mir.core.*
import zio.json.*

/**
 * 仓库的一页（#1961，用户 12-14 定，原版没有）：一个仓库分几页，第一页是「默认」页（不能改名、删除），其余是玩家自建的（如「小极品」「药品」）。
 * 发给客户端的仓库就是按先后排好的这些页（ServerMsg.Storage）。同名可叠的东西只在同一页里并成一叠。
 */
final case class Shelf(name: String, items: List[ItemInstance])

object Shelf:
  /** 默认页的名字：旧存档的东西、交易所退回的、没指明哪页存的都进这一页 */
  val Default = "默认"

  given JsonCodec[Shelf] = DeriveJsonCodec.gen

/**
 * 存档里的一个自建页（#1961）：名字和放在这页的物品编号。东西本身照旧全在 CharacterData.storage 一张单子里，这里只记归哪页——
 * 退回认不得分页的旧版时东西一件不少（只是都回到一页里），没写进任何自建页的都算默认页。
 */
final case class ShelfTag(name: String, items: List[ItemUid])

object ShelfTag:
  given JsonCodec[ShelfTag] = DeriveJsonCodec.gen

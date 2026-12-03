package mir.tuning

import mir.data.Catalog

/**
 * 行会表 guild.tsv（#1603）：键值表（读法见 KeyValueSchema），建会花费、人数上限、职位、行会战费用和时长、邀请和结盟等回答多久。
 * 规则代码（mir.rules.GuildRules，mir.social.Guilds，mir.world.PlayerOps）现查 `Tuning.current(GuildParams)(GuildParams.键)`，
 * 换表后马上生效（已经超过新上限的行会不拆，只是加不进新人；进行中的行会战照原来的结束时刻）。
 */
object GuildParams extends KeyValueSchema("guild.tsv"):
  val guildFoundGold     = int("guildFoundGold", 0, 2_000_000_000)
  val guildFoundItem     = word("guildFoundItem")
  val guildNameMaxBytes  = int("guildNameMaxBytes", 2, 64)
  val guildMembersMax    = int("guildMembersMax", 1, 10_000)
  val guildChiefsMax     = int("guildChiefsMax", 1, 100)
  val guildChiefTitle    = word("guildChiefTitle")
  val guildMemberRank    = int("guildMemberRank", 2, 1_000)
  val guildMemberTitle   = word("guildMemberTitle")
  val guildRankMax       = int("guildRankMax", 2, 1_000)
  val guildTitleMaxBytes = int("guildTitleMaxBytes", 2, 64)
  val guildNoticeMaxChars = int("guildNoticeMaxChars", 1, 10_000)
  val guildWarGold       = int("guildWarGold", 0, 2_000_000_000)
  val guildWarMs         = long("guildWarMs", 60_000L, 30L * 86_400_000L)
  val guildOfferMs       = long("guildOfferMs", 1_000L, 3_600_000L)

  constraint(v => v(guildMemberRank) <= v(guildRankMax))(v =>
    s"guildMemberRank（${v(guildMemberRank)}）不能大于 guildRankMax（${v(guildRankMax)}）"
  )

  override def verify(t: Tables, catalog: Catalog): List[String] = check(t(GuildParams), t.items)

  /** 建会要交的物品在物品表里有 */
  def check(v: Values, items: ItemTable): List[String] =
    Option.when(items.item(mir.core.ItemName(v(guildFoundItem))).isEmpty)(
      s"$file：guildFoundItem 的「${v(guildFoundItem)}」物品表 ${ItemTable.File} 里没有"
    ).toList

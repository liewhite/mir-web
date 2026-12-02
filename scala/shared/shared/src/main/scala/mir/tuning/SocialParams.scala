package mir.tuning

/**
 * 社交表 social.tsv（#1577，#1572 第 5 批）：键值表（读法见 KeyValueSchema），组队人数和分经验、好友上限、说话和私聊的字数。
 * 规则代码（mir.rules.GroupRules，mir.social.Groups、Friends、Whispers，mir.world.PlayerOps）现查 `Tuning.current.social(SocialParams.键)`，
 * 换表后马上生效（已经超过新上限的小组、好友名单不拆，只是加不进新人）。
 */
object SocialParams extends KeyValueSchema("social.tsv"):
  val File: String = file

  val groupMaxMembers = int("groupMaxMembers", 2, 100)
  val groupShareRange = int("groupShareRange", 0, 100)
  val groupExpBonus   = decimals("groupExpBonus", 0, 100, 1)
  val friendsMax      = int("friendsMax", 1, 1_000)
  val whisperMaxChars = int("whisperMaxChars", 1, 1_000)
  val sayMaxChars     = int("sayMaxChars", 1, 1_000)

  def decode(s: Sheet): Either[List[String], Values] = decodeWith(s)(identity)

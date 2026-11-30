package mir.model

/**
 * 召唤出来的宝宝品种。本服的成长（每级技能加成、血/攻击/防御魔防的底数折扣和道术加成）按品种查数值表 tables/pets.tsv；
 * 占哪个召唤技能的名额、召出它的技能见 SpellRules.slotOf / skillOf，走路出手节奏见 MonsterAi.petPace。
 * 白虎（#1336）占骷髅的名额。
 */
enum PetBreed(val label: String):
  case Skeleton extends PetBreed("骷髅")
  case Shinsu extends PetBreed("神兽")
  case WhiteTiger extends PetBreed("白虎")

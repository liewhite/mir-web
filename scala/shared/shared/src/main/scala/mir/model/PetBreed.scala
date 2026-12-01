package mir.model

/**
 * 召唤出来的宝宝品种。召出哪种怪、另一种形态、召唤技能、占谁的名额、道士几级起召出（#1539）和成长（每级技能加成、
 * 血/攻击/防御魔防的底数折扣和道术加成）都按品种查数值表 tables/pets.tsv；走路出手节奏按品种写在 MonsterAi.petPace。
 * 白虎（#1336）占骷髅的名额。
 */
enum PetBreed(val label: String):
  case Skeleton extends PetBreed("骷髅")
  case Shinsu extends PetBreed("神兽")
  case WhiteTiger extends PetBreed("白虎")

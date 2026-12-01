package mir.model

/**
 * 怪的类别（数值表 tables/monsters.tsv 的「类别」列，12-01 #1539 照原版数据表 Undead、Race 51～53 填）：
 * 技能伤害比例表 spell-vs.tsv 按它分（见 mir.tuning.Versus.of），圣言术只对不死系有效，图鉴、怪物信息标「不死系」。
 * 诱惑之光收不收不看它（看「不能诱惑」列）。
 */
enum MonsterKind(val label: String):
  /** 表里类别空着的怪 */
  case Common extends MonsterKind("普通")
  /** 不死系（骷髅、僵尸等） */
  case Undead extends MonsterKind("不死")
  /** 鸡、鹿、羊、狼、护卫 */
  case Animal extends MonsterKind("动物")

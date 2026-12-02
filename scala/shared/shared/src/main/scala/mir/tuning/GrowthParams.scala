package mir.tuning

import mir.data.Catalog

/**
 * 成长参数表 growth.tsv（#1576，#1572 第 4 批）：键值表（读法见 KeyValueSchema）。各职业每级的血蓝攻防在 level-vitals.tsv、level-stats.tsv。
 * 新角色带的东西在 starter-kit.tsv。
 * 规则代码（mir.rules.Leveling、mir.world.Character.newbie）现查 `Tuning.current.growth(GrowthParams.键)`，换表后马上生效。
 */
object GrowthParams extends KeyValueSchema("growth.tsv"):
  val File: String = file

  val expLinearFrom = int("expLinearFrom", 1, 1_000)
  val starterGold   = int("starterGold", 0, 2_000_000_000)

  def decode(s: Sheet): Either[List[String], Values] = decodeWith(s)(identity)

  /** 原版经验表里要有 1 ~ expLinearFrom 级（再往上都按 expLinearFrom 级那档），缺了那一级就永远升不上去 */
  def check(v: Values, catalog: Catalog): List[String] =
    val lv      = v(expLinearFrom)
    val missing = (1 to lv).filterNot(catalog.expToNext(_).isDefined)
    if missing.isEmpty then Nil else List(s"$file：expLinearFrom = $lv，原版经验表里没有第 ${missing.mkString("、")} 级")

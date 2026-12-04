package mir.tuning

/**
 * 成长参数表 growth.tsv（#1576，#1572 第 4 批）：键值表（读法见 KeyValueSchema）。各职业每级的血蓝攻防在 level-vitals.tsv、level-stats.tsv，升级要的经验在 exp.tsv（ExpTable，#1651）。
 * 新角色的等级（#1584 从 rates.tsv 搬来）在这里，带的东西在 starter-kit.tsv。
 * 规则代码（mir.rules.Leveling、mir.world.Character.newbie）现查 `Tuning.current.growth(GrowthParams.键)`，换表后马上生效。
 */
object GrowthParams extends KeyValueSchema("growth.tsv"):
  /** 本服改过（#1584 从 rates.tsv 搬来）：新建角色的初始等级 */
  val startLevel    = int("startLevel", 1, 60)
  val starterGold   = int("starterGold", 0, 2_000_000_000)

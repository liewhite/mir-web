package mir.tuning

/**
 * 雇佣兵的规矩 hire-rules.tsv（#1712）：键值表（读法见 KeyValueSchema）。规则代码（mir.rules.HireRules）现查
 * `Tuning.current(HireParams)(HireParams.键)`，换表后马上生效（上限改小了已雇的不赶走，只是不能再雇）。
 */
object HireParams extends KeyValueSchema("hire-rules.tsv"):
  /** 一人最多同时几个雇佣兵（用户 12-07 13:31 定 3） */
  val hireMax = int("hireMax", 0, 20)

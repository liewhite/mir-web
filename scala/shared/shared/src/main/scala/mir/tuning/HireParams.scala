package mir.tuning

/**
 * 雇佣兵的规矩 hire-rules.tsv（#1712）：键值表（读法见 KeyValueSchema）。规则代码（mir.rules.HireRules）现查
 * `Tuning.current(HireParams)(HireParams.键)`，换表后马上生效（上限改小了已雇的不赶走，只是不能再雇）。
 */
object HireParams extends KeyValueSchema("hire-rules.tsv"):
  /** 一人最多同时几个雇佣兵（用户 12-07 13:31 定 3） */
  val hireMax = int("hireMax", 0, 20)
  /**
   * 雇一次可以挑的时长（分钟，按写的先后列给玩家；用户 12-07 #1744 定，12-10 #1891 定 3 小时起租）：总价 = bot-hire.tsv 的价钱 × 分钟 ÷ hirePriceMinutes，
   * 只算主人在线的时间。最长 30 天。
   */
  val hireTerms = intSeq("hireTerms", 1, 43_200, 1)
  /** bot-hire.tsv 雇佣兵的价钱管多少分钟（用户 12-10 #1891 定 180 = 每 3 小时的价钱）。最长 30 天。 */
  val hirePriceMinutes = int("hirePriceMinutes", 1, 43_200)

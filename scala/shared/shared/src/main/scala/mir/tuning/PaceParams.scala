package mir.tuning

/**
 * 动作节奏表 pace.tsv（#1576，#1572 第 4 批）：键值表（读法见 KeyValueSchema），走跑出刀施法的时长、指令早到的宽容、冲撞和被推的时长、
 * 和 NPC 说话的距离。服务端按它判定、客户端按它预测，两边都经 mir.rules.Pace 现查 `Tuning.current.pace(PaceParams.键)`，换表后马上生效。
 */
object PaceParams extends KeyValueSchema("pace.tsv"):
  val walkMs        = int("walkMs", 100, 10_000)
  val runMs         = int("runMs", 100, 10_000)
  val hitAnimMs     = int("hitAnimMs", 100, 10_000)
  val spellAnimMs   = int("spellAnimMs", 100, 10_000)
  val earlyMs       = int("earlyMs", 0, 2_000)
  /** 冲撞每冲一格 = runMs ÷ 这个数（跟着跑步快慢走，#1584 改回占几分之几） */
  val rushStepDiv   = int("rushStepDiv", 1, 20)
  val rushDizzyMs   = int("rushDizzyMs", 0, 10_000)
  /** 被推后退一格 = walkMs ÷ 这个数（跟着走路快慢走，#1584 改回占几分之几） */
  val backstepDiv   = int("backstepDiv", 1, 20)
  val pushedPauseMs = int("pushedPauseMs", 0, 10_000)
  val npcRange      = int("npcRange", 1, 30)

  // 早到的宽容比一步还长，等于玩家能连走两步不等动画
  constraint(v => v(earlyMs) < math.min(v(walkMs), v(runMs)))(v => s"earlyMs（${v(earlyMs)}）要小于 walkMs、runMs")

  /** 冲撞一格、被推后退一格最短多少毫秒（#1584 前 rushStepMs、backstepMs 两个键的下限） */
  val MinStepMs = 50
  constraint(v => v(runMs) / v(rushStepDiv) >= MinStepMs)(v =>
    s"冲撞一格 = runMs ÷ rushStepDiv（${v(runMs)} ÷ ${v(rushStepDiv)} = ${v(runMs) / v(rushStepDiv)}）不能小于 $MinStepMs 毫秒"
  )
  constraint(v => v(walkMs) / v(backstepDiv) >= MinStepMs)(v =>
    s"被推后退一格 = walkMs ÷ backstepDiv（${v(walkMs)} ÷ ${v(backstepDiv)} = ${v(walkMs) / v(backstepDiv)}）不能小于 $MinStepMs 毫秒"
  )

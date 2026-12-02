package mir.tuning

/**
 * 动作节奏表 pace.tsv（#1576，#1572 第 4 批）：键值表（读法见 KeyValueSchema），走跑出刀施法的时长、指令早到的宽容、冲撞和被推的时长、
 * 和 NPC 说话的距离。服务端按它判定、客户端按它预测，两边都经 mir.rules.Pace 现查 `Tuning.current.pace(PaceParams.键)`，换表后马上生效。
 */
object PaceParams extends KeyValueSchema("pace.tsv"):
  val File: String = file

  val walkMs        = int("walkMs", 100, 10_000)
  val runMs         = int("runMs", 100, 10_000)
  val hitAnimMs     = int("hitAnimMs", 100, 10_000)
  val spellAnimMs   = int("spellAnimMs", 100, 10_000)
  val earlyMs       = int("earlyMs", 0, 2_000)
  val rushStepMs    = int("rushStepMs", 50, 10_000)
  val rushDizzyMs   = int("rushDizzyMs", 0, 10_000)
  val backstepMs    = int("backstepMs", 50, 10_000)
  val pushedPauseMs = int("pushedPauseMs", 0, 10_000)
  val npcRange      = int("npcRange", 1, 30)

  def decode(s: Sheet): Either[List[String], Values] =
    decodeWith(s)(identity).flatMap { v =>
      // 早到的宽容比一步还长，等于玩家能连走两步不等动画
      Either.cond(v(earlyMs) < math.min(v(walkMs), v(runMs)), v, List(s"$file：earlyMs（${v(earlyMs)}）要小于 walkMs、runMs"))
    }

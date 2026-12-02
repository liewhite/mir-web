package mir.tuning

import mir.data.ItemKind

/** 人机挑目标先看的一条（bot-tactics.tsv 的 targetOrder，#1580）：对得上的排在前面 */
enum BotPrey(val label: String):
  /** 血低于 switchLowHpPct */
  case LowHp     extends BotPrey("残血")
  case Wizard    extends BotPrey("法师")
  case PetTaoist extends BotPrey("带宝宝的道士")
  case Taoist    extends BotPrey("道士")
  case Warrior   extends BotPrey("战士")

/**
 * 人机打法参数表 bot-tactics.tsv（#1575，#1572 第 3 批）：键值表（读法见 KeyValueSchema），人机的反应快慢、找人和换目标的范围、
 * 喝药门槛、走位的距离、学会的技能等级。打法本身（先做什么后做什么）在 mir.world.BotAi，各档的等级、药量、掉率在 bots.tsv。
 * #1580 起也放挑目标的先后（targetOrder）和包裹里带的药、符、药粉是哪种物品（带几个在 bots.tsv，试炼房的回魔药在 trial.tsv）。
 * 规则代码经 mir.rules.BotTactics / BotSquads 现查 `Tuning.current.botTactics(BotParams.键)`，换表后在场的人机下一次想事情就按新数
 * （技能等级只管换表后新刷出的人机）。
 */
object BotParams extends KeyValueSchema("bot-tactics.tsv"):
  val File: String = file

  val thinkMs          = int("thinkMs", 50, 10_000)
  val thinkJitterMs    = int("thinkJitterMs", 1, 10_000)
  val aggroRange       = int("aggroRange", 0, 50)
  val helpRange        = int("helpRange", 0, 50)
  val switchCooldownMs = long("switchCooldownMs", 0, 600_000)
  val switchNear       = int("switchNear", 0, 50)
  val switchLowHpPct   = int("switchLowHpPct", 0, 100)
  val potionHpPct      = int("potionHpPct", 0, 100)
  val urgentHpPct      = int("urgentHpPct", 0, 100)
  val manaPct          = int("manaPct", 0, 100)
  val potionGapMs      = long("potionGapMs", 0, 60_000)
  val regroup          = int("regroup", 1, 50)
  val homeLeash        = int("homeLeash", 0, 50)
  val wanderPct        = int("wanderPct", 0, 100)
  val skillLevel       = int("skillLevel", 0, 3)
  val wideHitFoes      = int("wideHitFoes", 1, 8)
  val rushMinDist      = int("rushMinDist", 2, 20)
  val rushMaxDist      = int("rushMaxDist", 2, 20)
  val runBeyond        = int("runBeyond", 1, 50)
  val marchKeepUp      = int("marchKeepUp", 1, 50)
  val waypointReach    = int("waypointReach", 0, 50)
  val stuckWaitMs      = int("stuckWaitMs", 0, 10_000)
  val pathNodes        = int("pathNodes", 100, 100_000)
  val spawnSpread      = int("spawnSpread", 0, 30)
  val targetOrder      = choices("targetOrder", BotPrey.values.toSeq, _.label, 0)

  // ---------- 包裹里带的是哪种物品（#1580） ----------
  val hpPotion     = word("hpPotion")
  val mpPotion     = word("mpPotion")
  val urgentPotion = word("urgentPotion")
  val talisman     = word("talisman")
  val greyPowder   = word("greyPowder")
  val yellowPowder = word("yellowPowder")

  /** 带的物品在物品表里有，而且是对的那一类（慢回的血药、蓝药，一口回的急救药，护身符，绿毒、红毒药粉） */
  def check(v: Values, items: ItemTable): List[String] =
    import mir.model.PoisonKind
    val wants: List[(Key[String], String, ItemKind => Boolean)] = List(
      (hpPotion, "慢慢回血的药", { case k: ItemKind.Potion => !k.instant && k.hp > 0; case _ => false }),
      (mpPotion, "慢慢回蓝的药", { case k: ItemKind.Potion => !k.instant && k.hp <= 0 && k.mp > 0; case _ => false }),
      (urgentPotion, "一口回血的药", { case k: ItemKind.Potion => k.instant && k.hp > 0; case _ => false }),
      (talisman, "护身符", _ == ItemKind.Amulet(None)),
      (greyPowder, "绿毒药粉（灰色药粉）", _ == ItemKind.Amulet(Some(PoisonKind.Green))),
      (yellowPowder, "红毒药粉（黄色药粉）", _ == ItemKind.Amulet(Some(PoisonKind.Red)))
    )
    wants.flatMap { (k, what, ok) =>
      items.item(mir.core.ItemName(v(k))) match
        case None                       => List(s"$file：${k.name} 的「${v(k)}」物品表 ${ItemTable.File} 里没有")
        case Some(d) if !ok(d.kind)     => List(s"$file：${k.name} 的「${v(k)}」不是$what")
        case _                          => Nil
    }

  def decode(s: Sheet): Either[List[String], Values] =
    decodeWith(s)(identity).flatMap { v =>
      Either.cond(v(rushMinDist) <= v(rushMaxDist), v, List(s"$file：rushMinDist（${v(rushMinDist)}）不能大于 rushMaxDist（${v(rushMaxDist)}）"))
    }

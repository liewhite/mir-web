package mir.world

/**
 * 推不推得动（野蛮冲撞、抗拒火环、人机判断冲撞冲不冲得过去共用，#1652）。
 * 钉在原地的谁都推不动：怪物表「原地不动」的怪（原版 StickMode，冲撞和抗拒火环都跳过它）、人机档表「推不动」的那档人机（用户 12-04 #1652）；
 * 其余照等级规则（SpellRules.rushPushes、repelPush：比施法者等级低才可能推开）。每次现查生效的表，换表后马上按新的算。
 */
private[world] object Shove:
  def anchored(w: World, a: Actor): Boolean = a match
    case m: Monster => m.behavior.rooted
    case b: Bot     => w.bots.rankOf(b).exists(_.unpushable)
    case _          => false

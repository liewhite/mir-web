package mir.world

import mir.core.*
import mir.data.MapFlag
import mir.model.*
import mir.protocol.{Anchor, Tone}
import mir.rules.{ItemSounds, Mining, Pace, Pricing, Purse, Rng}
import mir.tuning.{MineHaul, MineOre}

import scala.collection.mutable

/**
 * 挖矿（#1286，规则见 mir.rules.Mining）：矿区地图上每个矿壁格的矿脉（第一次挖时才定下，开服重来，原版也是开服时建）。
 * 玩家拿着鹤嘴锄朝挡路的格子攻击时，Combat.attack 交到这里挖一下；不是矿区的图照样挥锄头，挖不出东西（原版也是）。
 */
final class Quarry(w: World):
  private val veins = mutable.HashMap.empty[Cell, Mining.Vein]
  /** 挖空、包裹满的提示上次发给这个人的时刻（自动一直挖时不刷屏） */
  private val hinted = mutable.HashMap.empty[ActorId, Millis]
  /** 同一个人隔多久才再提示一次（表 economy.tsv 的 mineHintGapMs） */
  private def HintGapMs: Long = mir.tuning.Tuning.current.economy(mir.tuning.EconomyParams.mineHintGapMs)

  /** 碎石飞溅在锄头落下那一帧（原版 HumActor.pas：重击第 5 帧） */
  private def ChipDelayMs: Int = Pace.HitAnimMs * 5 / 6
  /** 敲石头的音效编号 */
  private val StrikeStone = 91

  /** 这一下是挖矿：手上是还有持久的鹤嘴锄、朝着的格子是挡路的地形（墙、矿壁）。 */
  private[world] def facesRock(p: Player, dir: Dir): Boolean =
    val c = p.cell.step(dir)
    w.terrain.inside(c) && !w.terrain.walkable(c) &&
    p.worn.get(EquipSlot.Weapon).exists(wp => wp.dura > 0 && w.catalog.item(wp.name).exists(Mining.isPickaxe))

  /** 挖一下（挥锄头的动作、冷却由 Combat 管）。 */
  private[world] def dig(p: Player, dir: Dir): Unit =
    if w.mapDef.has(MapFlag.Mine) then
      given Rng    = w.rngOf
      val rock     = p.cell.step(dir)
      val vein     = veins.getOrElseUpdate(rock, Mining.Vein.fresh(w.now.value))
      val (left, r) = Mining.strike(vein, w.now.value)
      veins(rock) = left
      r match
        case Mining.Strike.Nothing   => ()
        case Mining.Strike.Exhausted => hint(p, "这处矿壁挖空了，换一处矿壁再挖")
        case Mining.Strike.Chip =>
          wearPickaxe(p)
          w.afterOn(p, ChipDelayMs) { me =>
            w.out.effect("effect", 8 * dir.ordinal, 3, 80, Anchor.OnCell(me.cell))
            w.out.sound(me.cell, StrikeStone)
          }
          val ore = Mining.ore()
          ore.haul match
            case MineHaul.Keep => keep(p, ore, Mining.purity())
            case MineHaul.Cash => cash(p, ore)

  private def hint(p: Player, text: String): Unit =
    if hinted.get(p.id).forall(w.now - _ >= HintGapMs) then
      hinted(p.id) = w.now
      w.out.notice(p, text, Tone.Bad)

  private def wearPickaxe(p: Player): Unit =
    given Rng = w.rngOf
    p.worn.get(EquipSlot.Weapon).foreach(wp => p.worn(EquipSlot.Weapon) = wp.copy(dura = math.max(0, wp.dura - Mining.wear())))

  /** 矿石进包裹：纯度存在持久里，持久上限是物品表的（原版 MakeMine）；包裹满了不出。 */
  private def keep(p: Player, o: MineOre, purity: Int): Unit =
    w.newItem(o.item).foreach { it =>
      if !Inventory.add(w.catalog, p, it.copy(dura = purity)) then hint(p, s"包裹满了，挖到的${o.item.value}放不下")
      else
        w.catalog.item(o.item).foreach(d => w.out.selfSound(p, ItemSounds.click(d)))
        w.out.notice(p, s"挖到 ${o.item.value}（纯度 ${Mining.shownPurity(purity)}）", Tone.Item)
    }

  /**
   * 不留的矿石当场换成金币（#1559）：价钱同卖给商店，包裹满了也照换。
   * 身上金币放不下时不换，矿石照留的那样进包裹（#2100）。
   */
  private def cash(p: Player, o: MineOre): Unit =
    w.catalog.item(o.item).map(Pricing.sell).filter(_ > 0).foreach { price =>
      Purse.add(p.gold, price) match
        case Right(g) =>
          p.gold = g
          w.out.selfSound(p, Sounds.money)
          w.out.notice(p, s"挖到 ${o.item.value}，换成 $price 金币", Tone.Item)
        case Left(_) =>
          given Rng = w.rngOf
          keep(p, o, Mining.purity())
    }

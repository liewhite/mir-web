package mir.world

import mir.core.*

/**
 * 随从（#1709）：谁有主人、主人带着谁，以及「跟着主人」的几条身子无关的规矩。
 * 随从是 Follower（宝宝是怪物身子、有主人的人机是人形身子），主人是 Player；两边的挂钩只由这里改（bind / release）。
 * 阵营、护主、经验掉落归属、PK、死亡掉落类别都只问 ownerOf（背后的主人），不按身子分支；
 * 跟随拴绳（离太远瞬移回去）、同图传送跟过去、换图带走、主人死了跟着死也在这里，宝宝和人机共用。
 * 怎么跟、打谁是大脑的事（MonsterAi、BotAi），不在这里。
 */
final class Retinue(w: World):

  /**
   * 认主：f 认 p 做主人、进 p 的随从名单（召唤、诱惑、上线换图带回、雇佣）。
   * f 自己带着随从（道士人机的宝宝）时，它们记的「主人那一边」跟着换成 f 现在站的那边。
   */
  private[world] def bind(f: Follower, p: Player): Unit =
    f.adopt(p)
    p.followers += f.id
    recamp(f)

  /** a 带着的随从重新认一遍 a（a 站的那边变了：认主、换表改了人机的阵营），一路往下 */
  private[world] def recamp(a: Actor): Unit = a match
    case q: Player =>
      followersOf(q).foreach {
        case g: Follower =>
          g.adopt(q)
          recamp(g)
        case _ => ()
      }
    case _ => ()

  /** f 不再跟着主人（死了）：从主人的随从名单里拿掉。返回主人（在本图的话） */
  private[world] def release(f: Actor): Option[Player] =
    f.master.flatMap(w.player).map { o =>
      o.followers -= f.id
      o
    }

  /**
   * 对象背后的玩家：没主人的玩家是他自己，有主人的顺着主人往上找到最上面那个（雇来的人机的宝宝 → 人机 → 雇主）；
   * 中间哪个主人不在本图就是 None（同原版：主人不在的宝宝不算谁的）。
   */
  private[world] def ownerOf(a: Actor): Option[Player] =
    @scala.annotation.tailrec def up(x: Actor, seen: Set[ActorId]): Option[Player] = x.master match
      case Some(id) if !seen(id) =>
        w.player(id) match
          case Some(m) => up(m, seen + x.id)
          case None    => None
      case Some(_) => None // 主人链绕回来了（不会发生：只有玩家能当主人、玩家只由 bind 挂主人）
      case None =>
        x match
          case p: Player => Some(p)
          case _         => None
    up(a, Set.empty)

  /**
   * 日志里写「最后一下是谁打的」（boss、人机死亡日志）：背后的玩家名（同 ownerOf）；中间经过有主人的人机（雇佣兵本人或它的宝宝打的）
   * 写明是哪个，如「甲的雇佣兵乙」（#1882）。背后没有真人（野怪、没主人的人机和它的宝宝、主人不在本图）为空，
   * 由调用方写怪名、人机名（#1968：原来按 ownerOf 取，没主人的人机返回了它自己的名字）。
   */
  private[world] def blame(a: Actor): Option[String] =
    personOf(a).map { o =>
      (Some(a) ++ a.master.flatMap(w.player)).collectFirst { case b: Bot if b.master.isDefined => b }
        .fold(o.charName)(b => s"${o.charName}的${w.bots.title(b)}${b.charName}")
    }

  /** boss、人机站点死亡日志的「最后一下」：背后有真人写 blame，没主人的人机（和它的宝宝）写那个人机的名字，野怪为空 */
  private[world] def lastHit(a: Actor): Option[String] = blame(a).orElse(ownerOf(a).map(_.charName))

  /** 对象背后的真人（ownerOf 里不是人机的）：PK 只在真人之间算，打没主人的人机和它的宝宝、被它们打都是打怪（#1440）。 */
  private[world] def personOf(a: Actor): Option[Person] = ownerOf(a).collect { case p: Person => p }

  /** p 直接带着的随从（在本图的，死了还没清掉的也算） */
  private[world] def followersOf(p: Player): Vector[Actor] = p.followers.toVector.flatMap(w.actor)

  /** p 带着的宝宝（怪物身子的随从）：存档、召唤名额、宝宝跟着主人变都只认它们 */
  private[world] def petsOf(p: Player): Vector[Monster] = followersOf(p).collect { case m: Monster => m }

  /** p 带着的全部随从，连随从的随从（雇来的道士人机的宝宝）：一个跟一个，先随从、后它带着的 */
  private[world] def retinueOf(p: Player): Vector[Actor] =
    followersOf(p).flatMap {
      case q: Player => q +: retinueOf(q)
      case a         => Vector(a)
    }

  /**
   * 跟随拴绳：f 离主人横或竖超过 Leash 格就瞬移到主人身后（ObjMon.pas MonsterObject.Run：abs(dx) > 20 or abs(dy) > 20 时
   * SpaceMove 到主人 GetBackPosition）。人机一边的不落进安全区（Placement.sideAllows，#1747）。返回是否瞬移了；主人不在本图、找不到空格（下回合再试）为 false。
   * 什么时候拴（休息的宝宝不拴）由大脑定：MonsterAi.hunt、Bots.think。
   */
  private[world] def leash(f: Actor): Boolean =
    f.master.flatMap(w.actor).exists { master =>
      f.cell.chebyshev(master.cell) > Retinue.Leash && {
        val to = w.freeCellNear(master.cell.step(master.dir.opposite), ok = w.grid.sideAllows(f))
        to.foreach { c =>
          w.out.sound(f.cell, Sounds.spaceOut)
          w.grid.teleportActor(f, c)
          w.out.sound(c, Sounds.spaceIn)
        }
        to.isDefined
      }
    }

  /** 主人在同图挪到 c（传送、瞬移回站点）：随从全跟过去，各找 c 附近的空格（人机一边的不找安全区里的，#1747；找不到的留原地） */
  private[world] def gather(p: Player, c: Cell): Unit =
    retinueOf(p).foreach(f => w.freeCellNear(c, ok = w.grid.sideAllows(f)).foreach(w.grid.teleportActor(f, _)))

  /** 主人离开本图（换图、下线、尸体清掉）：随从连随从的随从一起离开（宝宝进存档，人机随从由 Bots 收起） */
  private[world] def depart(p: Player): Unit =
    retinueOf(p).foreach {
      case b: Bot => w.bots.dismiss(b)
      case a      => if w.present(a) then w.remove(a)
    }

  /**
   * 主人（玩家、人机）死了，直接带着的随从跟着死（用户 12-01 #1547 定，宝宝、有主人的人机一样）。原版 ObjBase.pas 宝宝每步检查主人：
   * 主人死了 1 秒后宝宝血置 0（另有「主人死了宝宝叛变成野怪」的开关，默认关）；本服当场一起死。
   * 宝宝照正常死亡收尾（主人收到「你的宝宝 X 死了」，存档不再带）。没人杀它：不给经验、不掉东西、不算 PK（Vitals.killWithoutReward）；
   * 随从的随从由随从自己死时再跟着死。寄存着的诱惑宝宝（试炼房、卧龙山庄里，不在图上）不受影响。
   */
  private[world] def mourn(p: Player): Unit =
    followersOf(p).filter(!_.dead).toList.foreach(w.vitals.killWithoutReward)

object Retinue:
  /** 拴绳长度（格，monster-ai.tsv 的 petLeash） */
  def Leash: Int = mir.tuning.Tuning.current.monsterAi(mir.tuning.MonsterAiParams.petLeash)

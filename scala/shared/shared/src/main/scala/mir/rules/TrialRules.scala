package mir.rules

import mir.core.*
import mir.data.{GameData, ItemDef, ItemKind, dressSex}
import mir.model.{GearTier, ItemInstance, Job, Sex}
import mir.tuning.{TrialRoomParams, TrialTier, Tuning}

/**
 * 试炼房（#1515，用户 12-01 定，原版没有）：在盟重找「试炼使者」，挑一档（沃玛～终极）和对手职业，交门票进一间只有自己的试炼房，
 * 和一个同档的人机一对一；打赢必得一件（祝福油，终极档超级祝福油），另有机会得一件高一档、对手职业的装备。
 *
 * - 门票（用户定）：所选档的任意装备若干件（件数在 trial.tsv，#1522；档位按 GearTiers，不限职业，只收包裹里的；12-01 13:34 起不用凑一套，13:55 起头盔腰带靴子也算）加金币（trial.tsv），
 *   进房时扣掉，输了、超时、认输都不退。多于要的件数时先收不是极品的、再收持久低的（好的留给玩家）；客户端按同一个函数列出要收走哪几件。
 * - 对手：照人机（BotSquads）那一档的装备、技能和符、药粉，和挑战者同级（#1519）；房里只许喝蓝药（#1562），
 *   对手只带 trial.tsv 里那么多强效魔法药（够打满限时，用户 12-02 #1566），见 foeSupplies。
 * - 试炼房：游戏数据里标了 TRIAL 的图（tools/data/trial.json 的 SL01～SL20），一间同时只给一个挑战者（mir.world.TrialRooms），
 *   没有门、不进传送菜单；进房、限时、胜负、送回在 mir.world.Trials。
 * 档位表里的数（门票金币和装备件数、必掉、高一档装备机会、限时）在 trial.tsv；房里的落点、赢了多久送回在 trial-room.tsv（#1577）。
 */
object TrialRules:
  /** 一档的数（试炼房表 trial.tsv 的一行） */
  def tierOf(t: GearTier): TrialTier = Tuning.current.trials(t)

  /** 对手人机包裹里带的：道士的符和药粉照 bots.tsv 那一档，药只带 trial.tsv 的强效魔法药（#1566） */
  def foeSupplies(tier: GearTier, job: Job): List[(ItemName, Int)] =
    BotSquads.supplies(BotSquads.tierOf(tier).copy(hpPotions = 0, mpPotions = tierOf(tier).foeManaPotions, snow = 0), job)

  /** 这件能不能当门票（只看种类，不看档位）：装备都算（档位表里本来就只有装备；护身符、药粉不是装备，不算） */
  def counts(d: ItemDef): Boolean = d.kind match
    case ItemKind.Equip(_, _) => true
    case _                 => false

  /** 交得起的门票：要收走的装备和金币 */
  final case class Ticket(tier: GearTier, pieces: Vector[ItemInstance], fee: Gold):
    def uids: Set[ItemUid] = pieces.map(_.uid).toSet

  /**
   * 从包裹 bag 里配 tier 档的门票：挑 trial.tsv 里这一档要的件数的本档装备，多的先收不是极品的、再收持久低的（好的留给玩家）；
   * 缺的列出来（「还缺：祖玛档装备 2 件、金币 200000」）。item：物品名 → 物品表（查不到的不算）。
   */
  def ticket(tier: GearTier, bag: Iterable[ItemInstance], gold: Gold, item: ItemName => Option[ItemDef]): Either[String, Ticket] =
    val t    = tierOf(tier)
    val (fee, need) = (t.fee, t.pieces)
    val have = bag.toVector.filter(it => GearTiers.of(it.name).contains(tier) && item(it.name).exists(counts)).sortBy(it => (it.bonus.isDefined, it.dura))
    val got  = have.take(need)
    val missing = Option.when(got.size < need)(s"${tier.label}档装备 ${need - got.size} 件") ++
      Option.when(gold < fee)(s"金币 ${fee.value - gold.value}")
    if missing.nonEmpty then Left(s"门票不够，还缺：${missing.mkString("、")}")
    else Right(Ticket(tier, got, fee))

  /** 门票说明：「祖玛档的任意装备 5 件（武器、衣服、头盔、首饰、腰带、靴子都算，不限职业，从包裹里收），加 750000 金币」 */
  def ticketText(tier: GearTier): String =
    val t = tierOf(tier)
    s"${tier.label}档的任意装备 ${t.pieces} 件（武器、衣服、头盔、首饰、腰带、靴子都算，不限职业，从包裹里收），加 ${t.fee.value} 金币"

  /**
   * 打赢的奖励 tier 档、对手 foe、挑战者 sex：必得 trial.tsv 的必掉，另有机会得一件高一档装备（upgradeChoices 里随机一件）。
   */
  def prizes(tier: GearTier, foe: Job, sex: Sex, item: ItemName => Option[ItemDef])(using rng: Rng): List[ItemName] =
    val t     = tierOf(tier)
    val extra = Option.when(rng.random(1000) < t.upgradePerMille)(upgradeChoices(tier, foe, sex, item)).filter(_.nonEmpty).map(cs => cs(rng.random(cs.size)))
    t.prize :: extra.toList

  /**
   * 高一档装备的候选（按名字排）：高一档（GearTier.next）、归对手职业或谁都能穿（GearTiers.jobOf）的，衣服只要挑战者能穿的性别。
   * 终极档没有更高档，为空。
   */
  def upgradeChoices(tier: GearTier, foe: Job, sex: Sex, item: ItemName => Option[ItemDef]): Vector[ItemName] =
    tier.next.toVector.flatMap { up =>
      GearTiers.all.toVector.collect { case (n, t) if t == up => n }.sortBy(_.value).filter { n =>
        item(n).exists(d => GearTiers.jobOf(d).forall(_ == foe) && dressSex(d).forall(_ == sex))
      }
    }

  /**
   * 打赢后的全服公告（用户 12-01 定）：「甲 在试炼房（祖玛档）成功通过试炼，获得了 祝福油、圣战戒指！」。
   * 服务端收到「胜」的试炼日志（Chronicle.TrialEnded）时发给全部连接。
   */
  def fanfare(name: String, tier: GearTier, prizes: List[ItemName]): String =
    s"$name 在试炼房（${tier.label}档）成功通过试炼，获得了 ${prizes.map(_.value).mkString("、")}！"

  /** 全部试炼房：游戏数据里标了 TRIAL 的图，按编号排 */
  def rooms(d: GameData): Vector[MapId] = d.trialRooms

  private def k[A](key: TrialRoomParams.Key[A]): A = Tuning.current.trialRoom(key)

  /** 挑战者进房的落点、人机刷出的地方（试炼房借竞技场 0137 的地图，两处都在中间那块空地上） */
  def Entry: Cell = k(TrialRoomParams.entry)
  def FoeAt: Cell = k(TrialRoomParams.foeAt)
  /** 对手人机警戒离刷出点这么多格内的人（现在整间房），挨打记仇的追到再远一个施法距离（#1593，mir.world.Watch） */
  def FoeGuard: Int = k(TrialRoomParams.foeGuard)

  /** 结束后送回哪儿：地图表 tables/maps.tsv 的「试炼出口」（#1544；现在是盟重试炼使者（356,343）旁边） */
  def ExitMap: MapId = mir.tuning.Tuning.current.maps.trialExitMap
  def ExitAt: Cell   = mir.tuning.Tuning.current.maps.trialExitAt

  /** 打赢后过多久送回（这段时间可以捡掉在地上的奖励） */
  def LeaveMs: Long = k(TrialRoomParams.leaveMs)
  /** 还剩这么久时提醒一次 */
  def WarnMs: Long = k(TrialRoomParams.warnMs)
  /** 房间占到限时之后再多这么久（挑战者死在房里没点复活时，到点也会被送走）；过了别人就能进 */
  def HoldGraceMs: Long = LeaveMs + k(TrialRoomParams.holdExtraMs)

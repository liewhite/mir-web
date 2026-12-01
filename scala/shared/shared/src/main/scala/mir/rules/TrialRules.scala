package mir.rules

import mir.core.*
import mir.data.{GameData, ItemDef, MapFlag}
import mir.model.{EquipSlot, GearTier, ItemInstance, Job, Sex}
import mir.tuning.{TrialTier, Tuning}

/**
 * 试炼房（#1515，用户 12-01 定，原版没有）：在盟重找「试炼使者」，挑一档（沃玛～终极）和对手职业，交门票进一间只有自己的试炼房，
 * 和一个同档的人机一对一；打赢必得一件（祝福油，终极档超级祝福油），另有机会得一件高一档、对手职业的装备。
 *
 * - 门票（用户定）：所选档的首饰——项链 1、手镯 2、戒指 2（档位按 GearTiers，不限职业，只收包裹里的）——加金币（trial.tsv），进房时扣掉，
 *   输了、超时、认输都不退。同类首饰多于要的件数时先收不是极品的、再收持久低的（好的留给玩家）；客户端按同一个函数列出要收走哪几件。
 * - 对手：照人机（BotSquads）那一档的等级、装备、技能，房里不带药（地图标 NODRUG，谁都不能用药，mir176 自定、用户没说）。
 * - 试炼房：游戏数据里标了 TRIAL 的图（tools/data/trial.json 的 SL01～SL20），一间同时只给一个挑战者（mir.world.TrialRooms），
 *   没有门、不进传送菜单；进房、限时、胜负、送回在 mir.world.Trials。
 * 档位表里的数（金币、必掉、高一档装备机会、限时）在 trial.tsv；门票的件数、房里的落点、赢了多久送回是这里的常量。
 */
object TrialRules:
  /** 一档的数（试炼房表 trial.tsv 的一行） */
  def tierOf(t: GearTier): TrialTier = Tuning.current.trials(t)

  /** 门票里的一类首饰：叫法、认哪个装备位、要几件 */
  enum Jewel(val label: String, val slot: EquipSlot, val need: Int):
    case Necklace extends Jewel("项链", EquipSlot.Necklace, 1)
    case Bracelet extends Jewel("手镯", EquipSlot.BraceletL, 2)
    case Ring     extends Jewel("戒指", EquipSlot.RingL, 2)

  /** 这件算哪类首饰（护身符、药粉虽能戴手镯位但不是首饰，不算） */
  def jewelOf(d: ItemDef): Option[Jewel] = ItemKind.of(d) match
    case ItemKind.Equip(slots) => Jewel.values.find(j => slots.contains(j.slot))
    case _                     => None

  /** 交得起的门票：要收走的首饰（按项链、手镯、戒指排）和金币 */
  final case class Ticket(tier: GearTier, jewels: Vector[ItemInstance], fee: Gold):
    def uids: Set[ItemUid] = jewels.map(_.uid).toSet

  /**
   * 从包裹 bag 里配 tier 档的门票：每类首饰挑够件数；缺的列出来（「还缺：祖玛档手镯 1 件、金币 200000」）。
   * item：物品名 → 物品表（查不到的不算）。
   */
  def ticket(tier: GearTier, bag: Iterable[ItemInstance], gold: Gold, item: ItemName => Option[ItemDef]): Either[String, Ticket] =
    val fee = tierOf(tier).fee
    val ofTier = bag.toVector.filter(it => GearTiers.of(it.name).contains(tier))
    val picked = Jewel.values.toVector.map { j =>
      val have = ofTier.filter(it => item(it.name).flatMap(jewelOf).contains(j)).sortBy(it => (it.bonus.isDefined, it.dura))
      j -> have.take(j.need)
    }
    val missing = picked.collect { case (j, got) if got.size < j.need => s"${tier.label}档${j.label} ${j.need - got.size} 件" } ++
      Option.when(gold < fee)(s"金币 ${fee.value - gold.value}")
    if missing.nonEmpty then Left(s"门票不够，还缺：${missing.mkString("、")}")
    else Right(Ticket(tier, picked.flatMap(_._2), fee))

  /** 门票说明：「祖玛档项链 1 件、手镯 2 件、戒指 2 件（不限职业，从包裹里收），加 500000 金币」 */
  def ticketText(tier: GearTier): String =
    s"${tier.label}档${Jewel.values.map(j => s"${j.label} ${j.need} 件").mkString("、")}（不限职业，从包裹里收），加 ${tierOf(tier).fee.value} 金币"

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
  def rooms(d: GameData): Vector[MapId] = d.maps.filter(_.has(MapFlag.Trial)).map(_.id).sortBy(_.value).toVector

  /** 挑战者进房的落点、人机刷出的地方（试炼房借竞技场 0137 的地图，两处都在中间那块空地上，相隔 8 格） */
  val Entry: Cell = Cell(11, 22)
  val FoeAt: Cell = Cell(19, 14)

  /** 结束后送回哪儿：盟重试炼使者（356,343）旁边 */
  val ExitMap: MapId = MapId("3")
  val ExitAt: Cell   = Cell(355, 345)

  /** 打赢后过多久送回（这段时间可以捡掉在地上的奖励） */
  val LeaveMs: Long = 30_000
  /** 还剩这么久时提醒一次 */
  val WarnMs: Long = 60_000
  /** 房间占到限时之后再多这么久（挑战者死在房里没点复活时，到点也会被送走）；过了别人就能进 */
  val HoldGraceMs: Long = LeaveMs + 30_000

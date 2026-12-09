package mir.world

import mir.core.*

/**
 * 一家（#1865）：认这一家用领头的人的对象编号。有领头的人的：领头的（真人，或没主人的人机）和他所有的随从（宝宝、雇佣兵、
 * 雇佣兵的宝宝……，Retinue.ownerOf 顺着主人往上找到的那个玩家）；没有的（野怪、守卫、主人不在本图的宝宝）自成一家，用它自己的编号。
 */
final case class House(head: ActorId)

/**
 * 家（#1865，用户 12-09 21:50 定）：谁跟谁是一家、两家结没结仇、一家主动去打谁，原来散在 Hostility.provoked、Justice.defends、
 * 人机三种挑目标策略里各判一遍，合成这三个概念：
 *  - 一家：领头的人加上他所有的随从（House）；
 *  - 仇按家记：两家之间 Grudge.Ms 内谁动过谁（账在 Actor.assaults），两家的成员就互相能打（Feuds）。认哪个方向看是谁记仇（#1873）：
 *    阵营表「挨打才还手」（Hostility.provoked）任一方向；真人一家（Feuds.owed）记别的真人家只认对方动过我们（原版宝宝只打打过主人的），
 *    记人机家任一方向（#1865 A 条）；人机一家只认对方动过我们（Feuds.struckUs，用户 12-09 定：范围招误伤的路人不追）。
 *    阵营表（Side.stance）仍管两边能不能打：「挨打才还手」的两边结了仇才打，「不打」的结了仇也不打；
 *    两个真人家之间照旧还要过攻击模式和安全区（Justice.defends），野怪、守卫照原版只认最后打它的那个（Hostility.provoked）；
 *  - 主动打谁看领头的人的差事（wants）：随从跟着领头的——真人一家是野怪、结了仇的人家、领头的正打着的那家；
 *    人机一家是它挑目标策略（Targeting.wants：守点是警戒圈里的真人一家，追杀是悬赏目标一家，都另加动过我们的）。
 *    每个成员再按自己的拴绳和挑法挑一个打（人机 Targeting.pool / Valuer，宝宝照原版挑最近的 Hostility.nearestEnemy）。
 */
final class Houses(w: World):

  /** a 是哪一家 */
  def of(a: Actor): House = House(w.retinue.ownerOf(a).fold(a.id)(_.id))

  /** a 有领头的人（在真人一家或人机一家里），不是自成一家的野怪、守卫 */
  def headed(a: Actor): Boolean = w.retinue.ownerOf(a).isDefined

  /** 这一家在本图的成员（领头的在前，随从照 Retinue.retinueOf 的先后） */
  def members(h: House): Vector[Actor] = w.actor(h.head).fold(Vector.empty[Actor]) {
    case p: Player if p.master.isEmpty => p +: w.retinue.retinueOf(p)
    case a                             => Vector(a)
  }

  /** 记一笔：by 对 target 动了手，打掉 hp 血（下毒、打空守卫这类没掉血的记 0）；自己打自己不记 */
  private[world] def note(target: Actor, by: Actor, hp: Int): Unit =
    if target.id != by.id then target.assaults.note(Assault(by.id, of(by), w.now, hp))

  /** 和 ours 这几家结了仇的（见 Feuds）；ours 是这些对象各自的家 */
  def feuds(ours: Iterable[Actor]): Feuds = Feuds(ours.iterator.map(of).toSet)

  /** a、b 两家结了仇（任一方向） */
  def feud(a: Actor, b: Actor): Boolean = feuds(List(a))(b)

  /** a 那一家记 b 那一家的仇（Feuds.owed：b 是真人一家只认 b 动过 a 家，人机一家任一方向） */
  def owes(a: Actor, b: Actor): Boolean = feuds(List(a)).owed(b)

  /**
   * 和 ours 这几家结了仇的判断：Grudge.Ms 内 ours 的成员挨过那家的打，或那家的成员挨过 ours 的打。
   * 「打过我们的」一次收齐，「我们打过的」逐家看对方成员的账（按家缓存），一次想事情里对很多对象问时只算一遍。
   */
  final class Feuds private[Houses] (ours: Set[House]):
    private val since = w.now + (-Grudge.Ms)
    private val hitUs: Set[House] = ours.iterator.flatMap(h => members(h).iterator.flatMap(_.assaults.houses(since))).toSet -- ours
    private val known = scala.collection.mutable.HashMap.empty[House, Boolean]

    /** 任一方向：t 那家动过我们，或我们动过 t 那家 */
    def apply(t: Actor): Boolean = house(of(t))

    def house(h: House): Boolean =
      !ours(h) && (hitUs(h) || known.getOrElseUpdate(h, members(h).exists(_.assaults.byAny(ours, since))))

    /** 单向：t 那家动过我们（#1873） */
    def struckUs(t: Actor): Boolean = hitUs(of(t))

    /** 动过我们的那几家（找目标的候选只看它们，#1873） */
    def strikers: Set[House] = hitUs

    /**
     * 真人一家记的仇（#1873）：t 是真人一家的只认它动过我们（原版宝宝只打打过主人的，ref C# BaseObject.Base.cs IsAttackTarget；
     * 不然先动手的那家的宝宝会追着对方打、范围招误伤的路人也被宝宝追，打死了算主人杀人）；
     * t 是人机一家、野怪等任一方向（#1865 A 条：你或宝宝打了人机，一家都围上去）。
     */
    def owed(t: Actor): Boolean = w.retinue.ownerOf(t) match
      case Some(_: Person) => struckUs(t)
      case _               => apply(t)

  /**
   * 真人一家的差事（领头的 head 是真人；他的宝宝、雇佣兵和雇佣兵的宝宝都照它，雇佣兵另有拴绳和归属，Bodyguard）：
   * 没领头的人的（野怪等，能不能打由敌我表管），加上 provoked——这一家记着仇的（Feuds.owed）、领头的此刻正打着的那一家（Player.foe：亲手出手的目标）。
   */
  final class PersonDuty(head: Player):
    private val grudge = feuds(List(head))
    private val target = head.foe(w.now).flatMap(w.actor).map(of)

    /** 记着仇的、领头的正打着的那一家 */
    def provoked(t: Actor): Boolean = target.contains(of(t)) || grudge.owed(t)

    def apply(t: Actor): Boolean = !headed(t) || provoked(t)

  /**
   * 随从 f 主动去打 t 吗（跟着领头的人的差事）：领头的是真人照 PersonDuty，是人机照它挑目标的策略（Bots.wants）；
   * 主人不在本图（没有领头的）照原版见了敌人就打。没主人的（野怪、守卫、领头的人自己）不问这里。
   */
  def followerWants(f: Actor, t: Actor): Boolean = w.retinue.ownerOf(f) match
    case Some(h: Bot)    => w.bots.wants(h, t)
    case Some(h: Person) => PersonDuty(h)(t)
    case None            => true

package mir.data

/**
 * 一张图上许喝哪些药（喝药、换图时没回完的药、挂机自动喝药、人机带药和喝药都照它）：
 *  - Any：随便喝；
 *  - ManaOnly：只许只回蓝的药（魔法药一类），回血的（含血蓝都回的万年雪霜）不许——试炼房（用户 12-02 #1562 放开蓝药，人机也带蓝药喝；#1580 起写在 trial-room.tsv 的 drugs）；
 *  - Banned：一律不许（原版 NODRUG）；
 *  - NoInstant：一次回满的（太阳水、万年雪霜、疗伤药这类）不许，慢慢回的照喝——卧龙山庄（用户 12-02 #1570，写在 manor.tsv 的 manorDrugs）。
 * 哪张图用哪条见 mir.rules.Drugs.at。
 */
enum DrugRule(val label: String):
  case Any      extends DrugRule("随便喝")
  case ManaOnly extends DrugRule("只能喝魔法药")
  case Banned   extends DrugRule("不能用药")
  case NoInstant extends DrugRule("不能喝一次回满的药")

  /** 回 hp 血、mp 蓝的慢回药许不许（只许魔法药的图上，带回血的药都不许） */
  def permits(hp: Int, mp: Int): Boolean = this match
    case Any | NoInstant => true
    case ManaOnly        => hp <= 0 && mp > 0
    case Banned          => false

  /** 慢回的血许不许接着回（换图时待回池里没回完的血，Refill.admitted） */
  def mendsHp: Boolean = this match
    case Any | NoInstant   => true
    case ManaOnly | Banned => false

  /** 慢回的蓝许不许接着回（同上） */
  def mendsMp: Boolean = this match
    case Any | NoInstant | ManaOnly => true
    case Banned                     => false

  /** 这瓶药许不许喝 */
  def permits(k: ItemKind.Potion): Boolean = this match
    case NoInstant => !k.instant
    case _         => permits(k.hp, k.mp)

  /** 说明里的一句：「房里只能喝魔法药」（试炼房说明、进房提示用） */
  def inRoom: String = s"房里$label${if this == Any then "药" else ""}"

  /** 不许时给玩家看的话 */
  def refusal: String = this match
    case ManaOnly  => "这里只能喝魔法药"
    case NoInstant => "这里不能喝一次回满的药"
    case _         => "这里不能用药"

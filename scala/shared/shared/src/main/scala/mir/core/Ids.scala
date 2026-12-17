package mir.core

import zio.json.JsonCodec

/**
 * 各种编号：底层都是数或字符串，用不透明类型分开，编译期就不能混用（比如把物品编号当角色编号传）。
 * JSON 编码就是底层的数或字符串。
 */

/** 世界里的对象（玩家、怪物、NPC）编号，由世界分配。 */
opaque type ActorId = Int
object ActorId:
  def apply(n: Int): ActorId                  = n
  extension (id: ActorId) def value: Int      = id
  given JsonCodec[ActorId]                    = JsonCodec.int
  given Ordering[ActorId]                     = Ordering.Int

/** 一件具体物品（实例）的编号：同名的两瓶药编号不同。 */
opaque type ItemUid = Long
object ItemUid:
  def apply(n: Long): ItemUid                 = n
  extension (id: ItemUid) def value: Long     = id
  given JsonCodec[ItemUid]                    = JsonCodec.long
  given Ordering[ItemUid]                     = Ordering.Long

/** 地上物品的编号（世界分配）。 */
opaque type GroundId = Int
object GroundId:
  def apply(n: Int): GroundId                 = n
  extension (id: GroundId) def value: Int     = id
  given JsonCodec[GroundId]                   = JsonCodec.int

/** 地上持续法术（火墙一格、困魔咒光圈一格）的编号（世界分配）。 */
opaque type FieldId = Int
object FieldId:
  def apply(n: Int): FieldId                  = n
  extension (id: FieldId) def value: Int      = id
  given JsonCodec[FieldId]                    = JsonCodec.int

/** 物品种类：数据表里的物品名（爆率、商品、存档都按名字引用）。 */
opaque type ItemName = String
object ItemName:
  def apply(s: String): ItemName              = s
  extension (n: ItemName) def value: String   = n
  given JsonCodec[ItemName]                   = JsonCodec.string
  given zio.json.JsonFieldDecoder[ItemName]   = zio.json.JsonFieldDecoder.string
  given zio.json.JsonFieldEncoder[ItemName]   = zio.json.JsonFieldEncoder.string

/** 怪物种类：数据表里的怪物名（刷怪、爆率按名字引用）。 */
opaque type MonsterName = String
object MonsterName:
  def apply(s: String): MonsterName            = s
  extension (n: MonsterName) def value: String = n
  given JsonCodec[MonsterName]                 = JsonCodec.string
  given zio.json.JsonFieldDecoder[MonsterName] = zio.json.JsonFieldDecoder.string
  given zio.json.JsonFieldEncoder[MonsterName] = zio.json.JsonFieldEncoder.string

/** 地图编号（如 "0" 比奇省、"D001"），也是素材目录名的来源。 */
opaque type MapId = String
object MapId:
  def apply(s: String): MapId                 = s
  extension (n: MapId) def value: String      = n
  given JsonCodec[MapId]                      = JsonCodec.string
  given zio.json.JsonFieldDecoder[MapId]      = zio.json.JsonFieldDecoder.string
  given zio.json.JsonFieldEncoder[MapId]      = zio.json.JsonFieldEncoder.string

/** 技能编号（数据表 Magic.id）。 */
opaque type SkillId = Int
object SkillId:
  def apply(n: Int): SkillId                  = n
  extension (id: SkillId) def value: Int      = id
  given JsonCodec[SkillId]                    = JsonCodec.int
  given zio.json.JsonFieldDecoder[SkillId]    = zio.json.JsonFieldDecoder.int
  given zio.json.JsonFieldEncoder[SkillId]    = zio.json.JsonFieldEncoder.int

/** 账号下的角色编号（服务端数据库分配）。 */
opaque type CharId = Long
object CharId:
  def apply(n: Long): CharId                  = n
  extension (id: CharId) def value: Long      = id
  given JsonCodec[CharId]                     = JsonCodec.long

/** 体力值。 */
opaque type Hp = Int
object Hp:
  def apply(n: Int): Hp = n
  val zero: Hp          = 0
  extension (h: Hp)
    def value: Int           = h
    def +(d: Int): Hp        = h + d
    def -(d: Int): Hp        = h - d
    def min(o: Hp): Hp       = math.min(h, o)
    def max(o: Hp): Hp       = math.max(h, o)
    def <=(o: Hp): Boolean   = h <= o
    def <(o: Hp): Boolean    = h < o
    def isDepleted: Boolean  = h <= 0
  given JsonCodec[Hp] = JsonCodec.int

/** 魔法值。 */
opaque type Mp = Int
object Mp:
  def apply(n: Int): Mp = n
  val zero: Mp          = 0
  extension (m: Mp)
    def value: Int         = m
    def +(d: Int): Mp      = m + d
    def -(d: Int): Mp      = m - d
    def min(o: Mp): Mp     = math.min(m, o)
    def max(o: Mp): Mp     = math.max(m, o)
    def <=(o: Mp): Boolean = m <= o
    def <(o: Mp): Boolean  = m < o
  given JsonCodec[Mp] = JsonCodec.int

/**
 * 金币（#2100 起 64 位；之前是 Int，过了 21.47 亿翻成负数）。身上上限在数值表（rates.tsv goldMax），
 * 加钱只经 mir.rules.Purse（唯一查上限的地方），所以这里没有 `+`。存档里旧的 Int 数照样读得进来。
 */
opaque type Gold = Long
object Gold:
  def apply(n: Long): Gold = n
  val zero: Gold           = 0L
  extension (g: Gold)
    def value: Long          = g
    /**
     * 旧存档里 Int 加法翻过上限变成的负数还原成真实数（只会翻一次，负数 + 2^32）；不是负数原样。
     * 12-17 线上刚子身上约 22.05 亿翻成 -20.9 亿，读档时靠它找回（#2100）。
     */
    def unwrapped: Gold      = if g >= 0 then g else g + (1L << 32)
    def -(o: Gold): Gold     = g - o
    def >=(o: Gold): Boolean = g >= o
    def <(o: Gold): Boolean  = g < o
  given JsonCodec[Gold] = JsonCodec.long

/** 经验值（高等级每级要几亿，见经验表 exp.tsv；经验倍率后会超过 Int）。 */
opaque type Exp = Long
object Exp:
  def apply(n: Long): Exp = n
  val zero: Exp           = 0L
  extension (e: Exp)
    def value: Long          = e
    def +(o: Exp): Exp       = e + o
    def -(o: Exp): Exp       = e - o
    def >=(o: Exp): Boolean  = e >= o
    def <(o: Exp): Boolean   = e < o
  given JsonCodec[Exp] = JsonCodec.long

/** 毫秒时刻：世界时钟（服务端开机后单调递增），只由服务端给出。 */
opaque type Millis = Long
object Millis:
  def apply(n: Long): Millis = n
  val zero: Millis           = 0L
  /** 永不到期（没有时限的状态，如魔法盾 #1970，按挡伤上限破） */
  val never: Millis          = Long.MaxValue
  extension (t: Millis)
    def value: Long               = t
    def +(ms: Long): Millis       = t + ms
    def -(o: Millis): Long        = t - o
    def <(o: Millis): Boolean     = t < o
    def <=(o: Millis): Boolean    = t <= o
    def >=(o: Millis): Boolean    = t >= o
    def >(o: Millis): Boolean     = t > o
  given JsonCodec[Millis] = JsonCodec.long
  given Ordering[Millis]  = Ordering.Long

/**
 * 指一个 NPC（数值表 npcs.tsv 的一行，#1829）：按「地图 + 名字」认，不按下标——换表后行的先后会变，同一张图上不许重名。
 */
final case class MerchantRef(map: MapId, name: String)
object MerchantRef:
  given JsonCodec[MerchantRef] = zio.json.DeriveJsonCodec.gen

/**
 * 传送菜单（数值表 teleports.tsv，#1532）的一个目的地：按「分组 + 名字」认，不按下标——
 * 换表后行的先后会变，页面没收到新表前点的旧按钮也不会被传到别处（新表里没有就拒绝）。
 */
final case class TeleportRef(group: String, name: String)
object TeleportRef:
  given JsonCodec[TeleportRef] = zio.json.DeriveJsonCodec.gen

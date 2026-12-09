package mir.client.ui

import mir.client.render.ViewOptions
import mir.model.{CharSettings, Job, PickupKind, SpecialFloor}
import mir.rules.{AutoRules, SpellRules, SwordRules}

/** 设置窗的一页 */
enum SettingTab(val label: String, val job: Option[Job] = None):
  case General extends SettingTab("通用")
  /** 自动打怪、喝药、捡物、随机这些挂机用的开关（用户 11-30 #1482 从通用页挪出来；#1483 起由页面执行，#1510 起页面在后台也跑） */
  case AutoPlay extends SettingTab("挂机")
  /** 只管本机画面和声音的开关（通用页放不下了，#1307 拆出来） */
  case Display extends SettingTab("画面")
  /** 职业页只给这个职业的角色显示（#1838，用户 12-09 定） */
  case Warrior extends SettingTab("战士", Some(Job.Warrior))
  case Wizard  extends SettingTab("法师", Some(Job.Wizard))
  case Taoist  extends SettingTab("道士", Some(Job.Taoist))

  /** 这个职业的角色看得到这一页：通用、挂机、画面都看得到，职业页只看自己的 */
  def visibleTo(me: Job): Boolean = job.forall(_ == me)

/**
 * 设置窗的一行（便利功能，原版靠外挂的做成开关，用户 #1137）。分两类，存的地方不同：
 * - Game：挂在角色上（换设备还在），改了发 UpdateSettings；挂机类（自动喝药、自动捡物……）由本页面执行（#1483，mir.auto.Pilot），
 *   页面开着就生效（后台靠 Pulse 推进，#1510）；
 * - Local：只影响本机画面和声音（血条、名字、音效），存浏览器 localStorage。
 */
enum SettingRow(val label: String):
  /** needs：前提开关（#1838，用户 12-09 定有依赖的跟着显示）：不满足就不显示这一行 */
  case GameToggle(text: String, get: CharSettings => Boolean, set: (CharSettings, Boolean) => CharSettings, needs: CharSettings => Boolean = _ => true)
      extends SettingRow(text)
  case GamePercent(text: String, get: CharSettings => Int, set: (CharSettings, Int) => CharSettings) extends SettingRow(text)
  /** 一行里几个小勾选（自动捡哪几类） */
  case GameChecks(text: String, boxes: List[SettingCheck]) extends SettingRow(text)
  /**
   * 自动捡装备「职业 × 档位」表的一行（#1301 的滑条，#1485 起每个职业一行）：「全部」、各档、「不捡」，
   * 管归这个职业的装备（谁都能穿的看自己职业那行）。只在开了自动捡、勾了「装备」时显示
   */
  case GameTier(text: String, job: Job) extends SettingRow(text)
  /** 自动捡小极品的拖动条（#1662，样子同上面的档位滑条）：1–10 点、「不捡」，拖到 N = 极品总点数 ≥ N 的提示并不管档位捡 */
  case GameSpecial(text: String) extends SettingRow(text)
  /** desktopOnly：只对鼠标有意义，触屏设备不显示 */
  case LocalToggle(text: String, get: ViewOptions => Boolean, set: (ViewOptions, Boolean) => ViewOptions, desktopOnly: Boolean = false)
      extends SettingRow(text)

  /** 这一行现在显不显示：档位滑条跟着「自动捡」和「装备」两个勾选，有前提开关的跟着前提，只管鼠标的行触屏不显示，其余常显 */
  def shown(s: CharSettings, touch: Boolean): Boolean = this match
    case GameTier(_, _)              => s.autoPickup && s.picks(PickupKind.Equip)
    case GameToggle(_, _, _, needs)  => needs(s)
    case LocalToggle(_, _, _, true)  => !touch
    case _                           => true

/** 一个小勾选：叫什么、怎么读、怎么改。 */
final case class SettingCheck(label: String, get: CharSettings => Boolean, set: (CharSettings, Boolean) => CharSettings)

object SettingRow:
  /**
   * 挂机页底部的挂机招式（#1839：放进「自动打怪」那行会超出窗口；#1851 起不分先后）：法师、道士开自动打怪时在这些招里按当时的局面
   * 挑预计伤害最高的那一下，都没蓝没符才上去砍；战士没有这行。
   */
  def autoPlayOrder(job: Job): Option[String] = AutoRules.autopilotOrder(job).map(o => s"挂机招式：$o")

  /** 挂机页底下的说明（#1483：挂机在页面里算，用户 11-30 定不支持脱机挂机） */
  val AutoPlayNote = "挂机要游戏页面开着：电脑切到后台照常挂，手机锁屏、电脑睡眠、断线时停下（喝药也停）"

  /**
   * 捡装备表某一行的行尾说明（#1485）：自己职业那行注明通用装备也按它（自己职业的行名本来就高亮）。
   * #1705 加了星王一挡后行变长，原「本职业，通用的也按这行」超出对话框，缩成 6 个字。
   * （#1628 去掉了别的职业行上的「比身上强的不管档位都捡」，那条规则换成了「自动捡小极品」开关。）
   */
  def tierNote(row: Job, me: Job): Option[String] =
    Option.when(row == me)("通用也按这行")

  /**
   * 小极品拖动条的各挡（#1662，用户 12-04 定「从 1 到 10，拖到 5 表示捡 5 以上的」）：1–10 点，最后一挡「不捡」（和档位滑条一样）。
   * 只是拖动条能选的范围，由界面定；门槛是玩家存在角色上的值。
   */
  val SpecialMaxPoints = 10
  val specialStops: List[SpecialFloor] = (1 to SpecialMaxPoints).toList.map(SpecialFloor.AtLeast(_)) :+ SpecialFloor.Off

  def specialLabel(f: SpecialFloor): String = f match
    case SpecialFloor.AtLeast(n) => n.toString
    case SpecialFloor.Off        => "不捡"

  /** 百分比一次调多少、最大多少 */
  val PercentStep = 5
  val PercentMax  = 95

  /**
   * 设置窗的分页：通用（操作）、挂机（自动打怪/喝药/捡物/随机，#1482）、画面声音各一页，职业自动技能各一页
   * （每次现算：文字里有数值表里的数，换表后跟着变，#1452）
   */
  def tabs: List[(SettingTab, List[SettingRow])] = List(
    SettingTab.General -> List(
      LocalToggle(
        "原版鼠标操作（左键走、右键跑、点怪打，F1-F8 技能放向鼠标；关掉换回摇杆、攻击键）",
        _.classicControls, (o, v) => o.copy(classicControls = v), desktopOnly = true),
      LocalToggle(
        "原版操作也显示技能环（右下角 F1-F8，看冷却；点一下打锁定的，鼠标停上去看说明）",
        _.classicSkillRing, (o, v) => o.copy(classicSkillRing = v), desktopOnly = true),
      GameToggle("点一下怪就一直打到死", _.stickyAttack, (s, v) => s.copy(stickyAttack = v)),
      GameToggle(
        "持续施法（亲手对怪放一次攻击技能就一直放到它死；走动、普攻、没蓝没符就停）",
        _.sustainCast, (s, v) => s.copy(sustainCast = v))
    ),
    SettingTab.AutoPlay -> List(
      GameToggle(
        s"自动打怪（打 ${AutoRules.HuntRadius} 格内最近的野怪，法师道士 ${AutoRules.CastHuntRadius} 格走近再放；被打还手，动摇杆停；出招见底部）",
        _.autoHunt, (s, v) => s.copy(autoHunt = v)),
      GameToggle(
        s"自动随机（要开自动打怪：附近没怪、停手 ${AutoRules.RandomQuietMs / 1000} 秒就用随机传送卷飞走，有怪停下打；安全区不飞）",
        _.autoRandom, (s, v) => s.copy(autoRandom = v), _.autoHunt),
      GameToggle("自动捡附近的物品（总开关）", _.autoPickup, (s, v) => s.copy(autoPickup = v)),
      GameToggle(
        "自动打怪时先捡东西（打死怪先捡完附近该捡的再找下一只；关着是附近怪都打完才捡）",
        _.pickupFirst, (s, v) => s.copy(pickupFirst = v), s => s.autoHunt && s.autoPickup),
      // 金币、药品不在这里（#1762：怪掉的直接进包裹，地上的只能手动捡）
      GameChecks("捡：", PickupKind.choices.map(k =>
        SettingCheck(k.label, _.pickupKinds(k), (s, v) => s.copy(pickupKinds = if v then s.pickupKinds + k else s.pickupKinds - k))) :+
        // #1715：名单在 auto.tsv specialPickups
        SettingCheck("特殊", _.pickupSpecial, (s, v) => s.copy(pickupSpecial = v))),
      GameTier("战士装备：", Job.Warrior),
      GameTier("法师装备：", Job.Wizard),
      GameTier("道士装备：", Job.Taoist),
      GameSpecial("小极品（极品+N以上提示并捡）："),
      GamePercent("血低于多少喝普通红药（金创药，慢慢回）", _.autoHpPercent, (s, v) => s.copy(autoHpPercent = v)),
      GamePercent("血低于多少喝救急药（太阳水类，一口回）", _.rescueHpPercent, (s, v) => s.copy(rescueHpPercent = v)),
      GamePercent("血低于多少用随机卷飞走（安全区不飞）", _.fleeHpPercent, (s, v) => s.copy(fleeHpPercent = v)),
      GamePercent("蓝低于多少喝蓝药（没蓝药时用太阳水类）", _.autoMpPercent, (s, v) => s.copy(autoMpPercent = v))
    ),
    SettingTab.Display -> List(
      LocalToggle("头顶显示血条", _.showHpBars, (o, v) => o.copy(showHpBars = v)),
      LocalToggle("地上物品显示名字", _.showItemNames, (o, v) => o.copy(showItemNames = v)),
      LocalToggle("比身上强的装备名字换色（粉紫）", _.upgradeHint, (o, v) => o.copy(upgradeHint = v)),
      LocalToggle("怪物显示名字", _.showMonsterNames, (o, v) => o.copy(showMonsterNames = v)),
      LocalToggle(
        "显示队友位置（小地图、大地图上橙点是同图队友，不论多远；组队窗口旁写每人在哪张图哪一格）",
        _.showMates, (o, v) => o.copy(showMates = v)),
      LocalToggle("音效", _.soundOn, (o, v) => o.copy(soundOn = v)),
      LocalToggle("背景音乐", _.musicOn, (o, v) => o.copy(musicOn = v))
    ),
    SettingTab.Warrior -> List(
      GameToggle("烈火冷却好了自动开（学会烈火剑法才生效）", _.autoFireSword, (s, v) => s.copy(autoFireSword = v)),
      GameToggle(
        s"逐日冷却好了自动蓄上，攻击的目标在面前 ${SwordRules.SunReach} 格直线内就打出去（学会逐日剑法才生效）",
        _.autoSunSword, (s, v) => s.copy(autoSunSword = v)),
      GameToggle(
        s"身边有 ${SwordRules.SmartWideHitMin} 只以上怪就自动用半月（学会半月弯刀才生效，1 只时普通砍不耗蓝；正前方没怪照常刺杀）",
        _.smartWideHit, (s, v) => s.copy(smartWideHit = v))
    ),
    SettingTab.Wizard -> List(
      GameToggle("魔法盾没开着就自动开（学会魔法盾才生效，蓝不够时等等再开）", _.autoMagicShield, (s, v) => s.copy(autoMagicShield = v))
    ),
    SettingTab.Taoist -> List(
      GameToggle(s"自动召唤骷髅（不满 ${SpellRules.SummonsEach} 只就召，要学会召唤骷髅、带护身符）", _.autoSummonSkeleton, (s, v) => s.copy(autoSummonSkeleton = v)),
      GameToggle(s"自动召唤神兽（不满 ${SpellRules.SummonsEach} 只就召，要学会召唤神兽、带护身符）", _.autoSummonShinsu, (s, v) => s.copy(autoSummonShinsu = v)),
      GameToggle(
        s"自动治愈术（自己、队友血低于 ${AutoRules.HealBelowPercent}% 就治最缺血的，要学会治愈术）",
        _.autoHeal, (s, v) => s.copy(autoHeal = v)),
      GameToggle("治疗宝宝（自动治愈术也治自己和队友的宝宝；关着只治自己和队友，手动放不受影响）", _.autoHealPets, (s, v) => s.copy(autoHealPets = v), _.autoHeal),
      GameToggle("自动神圣战甲术（加防御没了就补，身边的队友、宝宝一起加；要学会、带护身符）", _.autoHolyArmor, (s, v) => s.copy(autoHolyArmor = v)),
      GameToggle("自动幽灵盾（加魔防没了就补，身边的队友、宝宝一起加；要学会、带护身符）", _.autoSoulShield, (s, v) => s.copy(autoSoulShield = v)),
      GameToggle("自动无极真气（加道术没了就补，冷却好了才放得出；开着时召唤的宝宝更强；要学会）", _.autoUltEnhancer, (s, v) => s.copy(autoUltEnhancer = v)),
      GameToggle(
        s"自动隐身术（安全区外隐身没了就补；打怪、放技能会现身，停手 ${AutoRules.ReHideAfterMs / 1000} 秒后再隐；要学会、带护身符）",
        _.autoInvisible, (s, v) => s.copy(autoInvisible = v)),
      GameToggle(
        "自动施毒（亲手持续施法的目标缺哪种毒补哪种；要学会施毒术、带药粉）",
        _.autoPoison, (s, v) => s.copy(autoPoison = v))
    )
  )

  /** 全部分页的行 */
  val all: List[SettingRow] = tabs.flatMap(_._2)

  def stepPercent(v: Int, up: Boolean): Int =
    if up then math.min(PercentMax, v + PercentStep) else math.max(0, v - PercentStep)

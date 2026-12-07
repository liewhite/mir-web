package mir.tuning

import mir.core.{Cell, MapId}
import mir.data.Catalog

/**
 * 试炼房表 trial-room.tsv（#1577，#1572 第 5 批）：键值表（读法见 KeyValueSchema），房里的落点、打赢后多久送回、还剩多久提醒、房间多占多久；
 * #1580 加房里的规矩：诱惑宝宝许不许带、许不许随机传送、许喝哪些药。
 * 各档的门票、奖励、限时在 trial.tsv；打完送回哪儿在地图表 maps.tsv 的「试炼出口」。
 * 规则代码（mir.rules.TrialRules、mir.world.Trials）现查 `Tuning.current.trialRoom(TrialRoomParams.键)`，换表后下一个进房的人起生效。
 */
object TrialRoomParams extends KeyValueSchema("trial-room.tsv"):
  val entry       = cell("entry")
  val foeAt       = cell("foeAt")
  /** 对手人机警戒离刷出点多远（#1593） */
  val foeGuard    = int("foeGuard", 1, 200)
  val leaveMs     = long("leaveMs", 0, 600_000)
  val warnMs      = long("warnMs", 0, 3_600_000L)
  val holdExtraMs = long("holdExtraMs", 0, 600_000)
  /** 诱惑来的宝宝许不许进房（#1580，原写在代码里：不许） */
  val tamedPets   = flag("tamedPets")
  /** 雇佣兵许不许进房（#1712，用户 12-07 定：不许，同诱惑宝宝） */
  val hirelings   = flag("hirelings")
  /** 赏金猎人许不许跟进房（#1723，用户 12-07 定：不许、目标在房里不计时） */
  val hunters     = flag("hunters")
  /** 房里许不许随机传送（#1580，原写在代码里：不许，#1560） */
  val randomMove  = flag("randomMove")
  /** 房里许喝哪些药（#1580，原写在代码里：只能喝魔法药，#1562） */
  val drugs       = choice("drugs", mir.data.DrugRule.values.toSeq, _.label)


  override def verify(t: Tables, catalog: Catalog): List[String] = check(t.trialRoom, catalog.data.trialRooms, catalog)

  /** 落点在每间试炼房图内（能不能走由服务端换表时查地形） */
  def check(v: Values, rooms: Seq[MapId], catalog: Catalog): List[String] =
    for
      room       <- rooms.toList
      m          <- catalog.map(room).toList
      (k, c)     <- landingCells(v)
      if c.x >= m.width || c.y >= m.height
    yield s"$file：$k ${c.x},${c.y} 超出试炼房 ${room.value}（${m.width}×${m.height}）"

  def landingCells(v: Values): List[(String, Cell)] = List("entry" -> v(entry), "foeAt" -> v(foeAt))

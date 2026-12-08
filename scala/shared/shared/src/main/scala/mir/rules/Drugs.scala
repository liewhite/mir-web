package mir.rules

import mir.data.{DrugRule, MapDef, MapFlag}

/** 一张图上许喝哪些药 */
object Drugs:
  /** 试炼房按 trial-room.tsv 的 drugs（#1580；内置只能喝魔法药），花钱进的场所（卧龙山庄、火龙神殿）按 manor.tsv 那一列的 manorDrugs（#1570、#1759），别的图带 NODRUG 的一律不许 */
  def at(m: MapDef): DrugRule =
    ManorRules.venueAt(m).fold(
      if m.has(MapFlag.Trial) then mir.tuning.Tuning.current.trialRoom(mir.tuning.TrialRoomParams.drugs)
      else if m.has(MapFlag.NoDrug) then DrugRule.Banned
      else DrugRule.Any
    )(_.drugs)

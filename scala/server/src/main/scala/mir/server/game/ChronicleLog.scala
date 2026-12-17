package mir.server.game

import mir.core.*
import mir.data.Catalog
import mir.rules.{HireRules, RandomUpgrade}
import mir.world.{Chronicle, DeathVerdict, HireEnd, Slayer}

/**
 * 世界报来的事（Chronicle）写成服务端日志的一行（journalctl 里查）：
 * boss 刷出、死亡、被诱惑（#1277、#1404，含虎卫、鹰卫；卧龙山庄的庄主、星王长老这类「boss报告」档人机的刷出、死亡，#1620；deploy/jvm/bosses.sh log 查），玩家死亡（#1338，deploy/jvm/deaths.sh 查），
 * 宝宝死亡（#1400，journalctl -u mir176 | grep 宝宝死亡），人机发呆（#1707，grep 人机发呆），雇佣兵雇用和契约结束（#1882，grep 雇佣兵）。
 * 改这里的行首字样要同步改那两个脚本的 grep。
 */
object ChronicleLog:
  import BossReport.{cell, mapName, time}

  /** map：事发的图；account：角色名 → 账号（在线的才查得到） */
  def line(catalog: Catalog, map: MapId, e: Chronicle, account: String => Option[String]): String = e match
    case Chronicle.BossSpawned(m, at) => s"boss 刷出：${m.value} ${mapName(catalog, map)} ${cell(at)}"
    case Chronicle.BossSlain(m, at, owner, killer, respawn) =>
      val next = respawn.fold("不是刷怪点刷的，不会补")(t => s"下次刷新 ${time(t)}")
      s"boss 死亡：${m.value} ${mapName(catalog, map)} ${cell(at)}，归属 ${owner.getOrElse("无")}，最后一下 ${killer.getOrElse("无")}，$next"
    case Chronicle.BossTamed(m, at, by, respawn) =>
      val who  = account(by).fold(by)(a => s"$by（账号 $a）")
      val next = respawn.fold("不是刷怪点刷的，不会补")(t => s"下次刷新 ${time(t)}")
      s"boss 被诱惑：${m.value} ${mapName(catalog, map)} ${cell(at)}，被 $who 收成宝宝，$next"
    case Chronicle.PetSlain(master, pet, level, at, by) =>
      val who = account(master).fold(master)(a => s"$master（账号 $a）")
      s"宝宝死亡：$who 的宝宝「${pet.value}」$level 级 ${mapName(catalog, map)} ${cell(at)}，被${slayer(by)}杀死"
    case Chronicle.PlayerSlain(victim, level, at, by, verdict, pk, lost) =>
      val who  = account(victim).fold(victim)(a => s"$victim（账号 $a）")
      val drop = if lost.isEmpty then "" else s"，掉了：${lost.map(RandomUpgrade.shownName).mkString("、")}"
      s"玩家死亡：$who $level 级 ${mapName(catalog, map)} ${cell(at)}，被${slayer(by)}杀死，${judged(verdict)}，死时 PK 值 $pk$drop"
    case Chronicle.PokerHand(npc, stake, hand, net, board, events) =>
      val who  = (n: String) => account(n).fold(n)(a => s"$n（账号 $a）")
      val nets = net.map((n, d) => s"${who(n)} ${if d > 0 then s"+$d" else d.toString}").mkString("，")
      s"德州扑克：${mapName(catalog, map)} ${npc} ${stake} 第 $hand 手，$nets；公共牌 ${if board.isEmpty then "（没发）" else board}${if events.isEmpty then "" else events.mkString("；经过：", "，", "")}"
    case Chronicle.PokerOverflow(name, lost) =>
      s"德州扑克：${account(name).fold(name)(a => s"$name（账号 $a）")} 离桌时金币超过上限，多出的 $lost 没了"
    case Chronicle.GoldRestored(name, saved, real, owed) =>
      s"金币溢出还原：${account(name).fold(name)(a => s"$name（账号 $a）")} 存档金币 $saved 还原成 $real，身上放到上限，记成待领 $owed"
    case Chronicle.PetStacked(master, pet, at) =>
      s"宝宝放不下：${master} 的宝宝「${pet.value}」在 ${mapName(catalog, map)} ${cell(at)} 周围 ${mir.world.Roster.PetSearchRadius} 格内没有空格，叠在主人脚下"
    case Chronicle.GarrisonSlain(name, at, owner, killer, lost, refill) =>
      val drop = if lost.isEmpty then "没掉东西" else s"掉了：${lost.map(RandomUpgrade.shownName).mkString("、")}"
      val next = refill.fold("表里没有这一档了或这档不补")(t => s"这组最早 ${time(t)} 补齐（到点这组还在打人、或图上没人就往后推）")
      s"boss 死亡：$name ${mapName(catalog, map)} ${cell(at)}，归属 ${owner.getOrElse("无")}，最后一下 ${killer.getOrElse("无")}，$drop，$next"
    case Chronicle.GarrisonMustered(post, names) =>
      s"boss 刷出：${names.mkString("、")} ${mapName(catalog, map)} 站点 ${cell(post)}"
    case Chronicle.BotStalled(name, rank, at, target, why) =>
      s"人机发呆：$rank $name ${mapName(catalog, map)} ${cell(at)}，目标在 ${cell(target)}，$why，已强行走向目标"
    case Chronicle.BotCast(name, rank, at, picked, options) =>
      s"人机挑招：$rank $name ${mapName(catalog, map)} ${cell(at)}，放 $picked；各招最高分：$options"
    case Chronicle.BotStep(name, rank, at, picked, options) =>
      s"人机走位：$rank $name ${mapName(catalog, map)} ${cell(at)}，选 $picked；各类最高分：$options"
    case Chronicle.TrialEnded(name, tier, foe, result, prizes) =>
      val who  = account(name).fold(name)(a => s"$name（账号 $a）")
      val got  = if prizes.isEmpty then "" else s"，得到：${prizes.map(_.value).mkString("、")}"
      s"试炼：$who 挑战${tier.label}档${foe.label}人机（${map.value}），${result.label}$got"
    case Chronicle.HireSigned(master, name, tier, job, minutes, gold, count) =>
      val who = account(master).fold(master)(a => s"$master（账号 $a）")
      s"雇佣兵雇用：$who 在${mapName(catalog, map)}雇了「$name」（${tier.label}档${job.label}），${HireRules.termText(minutes)}，花 $gold 金币，现在雇着 $count 个"
    case Chronicle.HireEnded(master, name, tier, job, leftMs, end) =>
      val who  = account(master).fold(master)(a => s"$master（账号 $a）")
      val left = if leftMs > 0 then s"，契约还剩 ${Minutes.text((leftMs + Minutes.Ms - 1) / Minutes.Ms)}" else ""
      s"雇佣兵结束：$who 的「$name」（${tier.label}档${job.label}）${mapName(catalog, map)}，${ended(end)}$left"

  private def slayer(s: Slayer): String = s match
    case Slayer.Mob(m)       => s"怪物「${m.value}」"
    case Slayer.Human(n)     => s"玩家「$n」"
    case Slayer.Bot(n)       => s"人机「$n」"
    case Slayer.Pet(m, host) => s"${host.getOrElse("（主人不在图上）")}的宝宝「${m.value}」"
    case Slayer.Unknown      => "不明来源（如下毒的人已离开）"

  private def ended(e: HireEnd): String = e match
    case HireEnd.Expired      => "到期走了"
    case HireEnd.MasterDied   => "主人死了跟着死"
    case HireEnd.Slain(by)    => s"战死，被${by.getOrElse("不明来源（如下毒的已离开）")}打死"
    case HireEnd.Withdrawn    => "这一档现在不雇了，契约作废"

  private def judged(v: DeathVerdict): String = v match
    case DeathVerdict.Arena       => "竞技地图不算 PK"
    case DeathVerdict.Murder      => "算谋杀（凶手 PK 值涨）"
    case DeathVerdict.SelfDefense => "死者先动手，凶手正当防卫"
    case DeathVerdict.GuildWar    => "行会战，不算 PK"
    case DeathVerdict.Ordinary    => "不算 PK"

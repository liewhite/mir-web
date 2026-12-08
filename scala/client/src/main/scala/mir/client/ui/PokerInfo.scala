package mir.client.ui

import mir.core.Gold
import mir.tuning.{PokerParams, PokerStake, Tuning}

/**
 * 德州扑克（#1774）在界面上的话：赌桌 NPC 的对话、选了一档后的说明和带入多少。纯函数，数全从 poker.tsv、poker-rules.tsv 现查。
 */
object PokerInfo:
  /** 不抽水、金币只在游戏里用（用户 12-08 定要写在游戏里） */
  val Fair = "不抽水，输赢都在玩家之间。金币仅限游戏内使用，禁止现实交易。"

  def stakes: Vector[PokerStake] = Tuning.current.poker.stakes
  def minPlayers: Int            = Tuning.current.pokerRules(PokerParams.pokerMinPlayers)

  /** 赌桌对话：玩法、规矩、各档链接（link：第几档 → 链接命令）。一行一段，对话框最多 9 行。 */
  def talk(name: String, link: Int => String): String =
    val rows = stakes.zipWithIndex.map((st, i) => s"<${st.name}  盲注 ${money(st.smallBlind)}、${money(st.bigBlind)}  带入 ${money(st.minBuyIn)}～${money(st.maxBuyIn)}/${link(i)}>")
    s"$name：德州扑克，凑够 $minPlayers 人开局，不抽水。\\无限注：每手最多押上自己桌上的筹码；\\牌局中入座的等下一手，两手之间才能补筹码；\\离座、走远、下线都把桌上的筹码换回金币。\\金币仅限游戏内使用，禁止现实交易。\\${rows.mkString("\\")}\\<离开/@exit>"

  /** 选了一档：说明和可选的带入额（钱不够最少带入的为空） */
  def buyIns(st: PokerStake, gold: Gold): (List[Line], List[Long]) =
    val have = gold.value.toLong
    val lines = List(
      Line(s"${st.name}：盲注 ${money(st.smallBlind)} / ${money(st.bigBlind)}，${st.seats} 个座位，凑够 $minPlayers 人开局", Tint.Title),
      Line(s"带入 ${money(st.minBuyIn)} 到 ${money(st.maxBuyIn)} 金币换成筹码，你有 ${money(have)}", Tint.Plain),
      Line("每手最多押上桌上的筹码；两手之间可以补，补完不超过带入上限", Tint.Plain),
      Line(Fair, Tint.Dim)
    )
    if have < st.minBuyIn then (lines :+ Line(s"金币不够：最少要带 ${money(st.minBuyIn)}", Tint.Bad), Nil)
    else
      val top  = have.min(st.maxBuyIn)
      val mid  = ((st.minBuyIn + top) / 2 / st.bigBlind * st.bigBlind).max(st.minBuyIn)
      (lines :+ Line("下面选带入多少：", Tint.Plain), List(st.minBuyIn, mid, top).distinct)

  /** 金币给人看：整万写「10 万」，上亿写「1.5 亿」，其余加逗号 */
  def money(n: Long): String = HireInfo.money(n)

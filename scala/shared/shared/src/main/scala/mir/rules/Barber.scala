package mir.rules

import mir.core.Gold
import mir.tuning.{Hairstyle, Tuning}

/**
 * 理发师换发型（#2095，用户 12-17 定）：盟重理发师（npcs.tsv 功能「理发」）那里挑一款，收这一款的金币（hairstyles.tsv 每款各自定价），
 * 当场换上，周围的人马上看到（发型在人物外观里）。已经是这一款的不收钱、不换。
 * 客户端确认前和服务端执行时用同一套；玩家确认时看到的价钱和此刻表里的不一样（换了表）就拒绝。
 */
object Barber:
  /** 全部款式（表里的顺序） */
  def styles: Vector[Hairstyle] = Tuning.current.hairstyles.styles

  def style(id: Int): Option[Hairstyle] = Tuning.current.hairstyles(id)

  /** 现在是 current 款、身上 gold 金币，能不能换成 id 款：不能的给原因 */
  def check(id: Int, current: Int, gold: Gold): Either[String, Hairstyle] =
    for
      s <- style(id).toRight("没有这款发型")
      _ <- Either.cond(id != current, (), s"你现在就是${s.name}")
      _ <- Either.cond(gold >= s.price, (), s"金币不够，换成${s.name}要 ${s.price.value} 金币")
    yield s

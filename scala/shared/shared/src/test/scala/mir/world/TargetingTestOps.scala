package mir.world

import mir.rules.BotTactics

/** 测试里只看挑目标时用：pool 现算、威胁只算我和主人挨的打（BotAi 另带上组层的同伴；#1860 从 Targeting 挪来，只给测试用） */
extension (t: Targeting)
  def pickNow(w: World, me: Player, mind: BotMind)(using BotTactics): Option[Actor] =
    t.pick(w, me, mind, t.pool(w, me, mind), Valuer(w, me, t, Vector(me) ++ me.master.flatMap(w.player)))

/** 打法表 escortBots（雇佣兵对人机，#1962）各列都写成 mode（还手 / 盯上就打 / 主动打）时跑 body；body 要在同一线程上同步跑完 */
def escortBotsAs[A](mode: String)(body: => A): A =
  val file = mir.tuning.BotParams.file
  val all  = mir.tuning.Builtin.files
  val src = all(file).split("\n", -1).map { l =>
    if l.startsWith("escortBots\t") then
      val c = l.split("\t", -1)
      c(1) = mode
      (2 to 7).foreach(c(_) = "")
      c.mkString("\t")
    else l
  }.mkString("\n")
  val t = mir.tuning.Tables.decode(all.updated(file, src)).fold(e => throw new AssertionError(e.mkString("；")), identity)
  mir.tuning.Tuning.withTables(t)(body)

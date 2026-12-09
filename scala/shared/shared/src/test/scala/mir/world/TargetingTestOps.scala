package mir.world

import mir.rules.BotTactics

/** 测试里只看挑目标时用：pool 现算、威胁只算我和主人挨的打（BotAi 另带上组层的同伴；#1860 从 Targeting 挪来，只给测试用） */
extension (t: Targeting)
  def pickNow(w: World, me: Player, mind: BotMind)(using BotTactics): Option[Actor] =
    t.pick(w, me, mind, t.pool(w, me, mind), Valuer(w, me, t, Vector(me) ++ me.master.flatMap(w.player)))

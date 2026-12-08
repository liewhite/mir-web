package mir.world

import mir.core.*
import mir.data.*
import mir.model.*
import mir.rules.{Pk, Rng, SafeZone, TrialRules}
import mir.terrain.Terrain
import mir.protocol.GameCmd
import mir.testkit.TestFiles
import zio.test.*

/**
 * 人机一边不碰安全区（#1737）：没主人的人机和它们的宝宝（骷髅、神兽是怪身子）不打安全区里的人、宝宝也不走进安全区；
 * 真人的宝宝照旧能进城。#1740 起对称：城里的人、宝宝也打不着城外的人机一边。规矩在 Look.truce（Hostility、客户端共用），
 * 走路在 Placement.walkableFor。
 */
object BotSafeZoneSpec extends ZIOSpecDefault:
  private lazy val catalog: Catalog = Catalog.decode(TestFiles.gameJson).fold(e => throw new AssertionError(e), identity)

  /** 盟重（有安全区），地形全空 */
  private def world(): World =
    val md = catalog.map(TrialRules.ExitMap).get
    val w  = World(catalog, md, Terrain.open(md.width, md.height), Rng.seeded(3), UidSource.counter(1_000_000), Millis(0))
    w.monsters.filter(_.master.isEmpty).foreach(w.remove)
    w

  private def person(w: World, name: String, at: Cell): Player =
    val d = CharacterData.newbie(catalog, name, Job.Warrior, Sex.Male, UidSource.counter(name.hashCode.abs.toLong * 1000))
    val p = w.player(w.join(d.copy(place = Place(w.mapId, at), level = 40))).get
    p.arrivedAt = Millis(-Pk.ArrivalGraceMs)
    p

  private def bot(w: World, at: Cell): Bot =
    val d = CharacterData.newbie(catalog, "猎人", Job.Taoist, Sex.Male, UidSource.counter(616161)).copy(place = Place(w.mapId, at), level = 40)
    val b = w.roster.place(d, Carried()) { (id, cell) =>
      val b = Bot(id, d.name, d.job, d.sex, d.hair, cell, d.dir, w.now)
      b.rank = Some("试炼祖玛")
      b
    }
    b.arrivedAt = Millis(-Pk.ArrivalGraceMs)
    b

  /** 认 owner 做主人的骷髅 */
  private def pet(w: World, owner: Player, at: Cell): Monster =
    val m = w.spawner.spawnMonster(catalog.monster(MonsterName("变异骷髅")).get, None, at, 0).get
    w.retinue.bind(m, owner)
    m

  def spec = suite("人机一边不碰安全区（#1737）")(
    test("人机和它的骷髅不把安全区里的人当敌人，出了安全区照打；真人的宝宝不受影响") {
      val w       = world()
      val (in, out) = cells(w)
      val hunter  = bot(w, out.step(Dir.Right, 3))
      val skel    = pet(w, hunter, out.step(Dir.Right, 2))
      val target  = person(w, "目标", in)
      val other   = person(w, "路人", out.step(Dir.Left, 4))
      val ownPet  = pet(w, other, out.step(Dir.Left, 3))
      val inside  = (w.isEnemy(hunter, target), w.isEnemy(skel, target), w.harms(skel, target))
      w.grid.teleportActor(target, out)
      val outside = (w.isEnemy(hunter, target), w.isEnemy(skel, target))
      assertTrue(
        inside == (false, false, false), outside == (true, true),
        w.walkableFor(skel)(in) == false, w.walkableFor(ownPet)(in), w.walkableFor(skel)(out.step(Dir.Down))
      )
    },
    test("反过来也一样（用户 12-07 #1740）：站在安全区里的人和他的宝宝打不着城外的人机和它的骷髅，出了城照打；野怪不受影响") {
      val w         = world()
      val (in, out) = cells(w)
      val hunter    = bot(w, out.step(Dir.Right, 3))
      val skel      = pet(w, hunter, out.step(Dir.Right, 2))
      val me        = person(w, "城里人", in)
      val myPet     = pet(w, me, in.step(Dir.Up))
      val wild      = w.spawner.spawnMonster(catalog.monster(MonsterName("鸡")).get, None, out.step(Dir.Left, 2), 0).get
      def hits(a: Actor, b: Actor) = (w.isEnemy(a, b), w.harms(a, b), w.canAttack(a, b))
      val inside =
        List(hits(me, hunter), hits(me, skel), hits(myPet, hunter), hits(myPet, skel), hits(hunter, myPet))
      val wildInside = w.canAttack(me, wild) && SafeZone.covers(w.mapId, myPet.cell)
      w.grid.teleportActor(me, out.step(Dir.Down))
      w.grid.teleportActor(myPet, out.step(Dir.Down).step(Dir.Left))
      val outside = List(hits(me, hunter), hits(me, skel), hits(myPet, hunter), hits(myPet, skel))
      assertTrue(
        inside.forall(_ == (false, false, false)), wildInside,
        outside.forall(_ == (true, true, true))
      )
    },
    test("不伤血的范围效果也停战（#1775）：城里的人放狮子吼吓不住城外贴身的人机，出了城就吓住") {
      val w         = world()
      val (in, out) = cells(w)
      val me        = person(w, "城里人", in)
      me.skills += LearnedSkill(Skill.LionRoar.id, Skill.MaxLevel, 0, None)
      me.mp = 10_000
      val hunter    = bot(w, out)
      def roar(): Unit =
        me.cooldown.clear()
        me.busyUntil = Millis.zero
        me.spellUntil = Millis.zero
        w.handle(me.id, GameCmd.Cast(Skill.LionRoar.id, None, me.cell))
        w.flush(): Unit
      def scared(a: Actor) = a.statuses.has(StatusKind.Paralyzed)
      roar()
      val fromTown = scared(hunter)
      // 逐日线上后几格同样挡停战：城里朝城外隔一格的人机打不到，线上没人就不出逐日、不白耗蓄力
      w.grid.teleportActor(hunter, out.step(Dir.Down))
      val sunFromTown = Combat.sunLine(w, me, Dir.Down)
      w.grid.teleportActor(hunter, out)
      w.grid.teleportActor(me, out.step(Dir.Right))
      roar()
      val outside = scared(hunter)
      assertTrue(!fromTown, outside, sunFromTown.isEmpty)
    },
    test("真打起来：目标站在安全区里，人机的骷髅只在外面转，不进城打他") {
      val w      = world()
      val (in, out) = cells(w)
      val hunter = bot(w, out.step(Dir.Right, 3))
      val skel   = pet(w, hunter, out)
      val target = person(w, "目标", in)
      target.lastRegen = Millis(Long.MaxValue / 2) // 只看挨没挨打，不让它自然回血
      val hp0    = target.hp
      skel.target = Some(target.id)
      val stepsIn = (1 to 200).count { _ =>
        w.tick(w.now + 50)
        w.flush(): Unit
        SafeZone.covers(w.mapId, skel.cell)
      }
      assertTrue(stepsIn == 0, target.hp == hp0)
    },
    test("瞬移和刷出不落进安全区（#1747）：人机的骷髅拴绳拉回、跟着同图聚拢、补召，最近的空格在城里也挑城外的；真人的宝宝照旧能进城") {
      val w         = world()
      val (in, out) = cells(w)
      val hunter    = bot(w, out)
      hunter.dir = Dir.Down // 拴绳拉到主人身后 = 往上一格 = 城里
      val far       = out.step(Dir.Down, mir.world.Retinue.Leash + 5)
      val skel      = pet(w, hunter, far)
      val leashed   = w.retinue.leash(skel)
      val afterLeash = skel.cell
      w.grid.teleportActor(skel, far)
      w.retinue.gather(hunter, in)
      val afterGather = skel.cell
      val conjured  = w.roster.conjure(hunter, catalog.monster(MonsterName("变异骷髅")).get, 1, in).get.cell
      val me        = person(w, "城里人", in.step(Dir.Up, 3))
      val myPet     = pet(w, me, far.step(Dir.Right, 3))
      w.retinue.gather(me, in)
      assertTrue(
        SafeZone.covers(w.mapId, in), leashed,
        !SafeZone.covers(w.mapId, afterLeash), afterLeash.chebyshev(out) <= 3,
        !SafeZone.covers(w.mapId, afterGather), !SafeZone.covers(w.mapId, conjured),
        SafeZone.covers(w.mapId, myPet.cell)
      )
    }
  )

  /** 安全区边上一对相邻的格：in 在安全区里、out 在外面（out 往下一格也在外面） */
  private def cells(w: World): (Cell, Cell) =
    val covered = (c: Cell) => SafeZone.covers(w.mapId, c)
    (for
      y <- (2 until w.terrain.height - 4).iterator
      x <- (6 until w.terrain.width - 6).iterator
      c  = Cell(x, y)
      if covered(c) && !covered(c.step(Dir.Down)) && !covered(c.step(Dir.Down, 2)) &&
        (1 to 4).forall(k => !covered(c.step(Dir.Down).step(Dir.Right, k)) && !covered(c.step(Dir.Down).step(Dir.Left, k)))
    yield (c, c.step(Dir.Down))).next()

package mir.server.tools

import mir.core.*
import mir.data.{Catalog, ItemDef, ItemEffects, ItemKind}
import mir.model.*
import mir.rules.{Charges, PassiveSkills, Rules, Shelves, Wear}
import mir.server.auth.Passwords
import mir.server.store.{Characters, Db}
import mir.server.Store
import mir.world.{CharacterData, Place}
import zio.json.*

/**
 * 测试服造号（#1706，用户 12-07 定：每次上测试服都建测试账号 11111/11111，角色按这次要测的功能配）。
 * 读一份 JSON 说明，在库里建（或重建）这个账号和下面的角色。只给本机测试服用：环境变量 MIR_STAGING=1 才肯跑，
 * 密码不受注册时的长度限制（11111 只有 5 位）。账号已在（上一轮测试留的、或线上恰好有人注册了同名）就改密码、
 * 删掉它原有的角色（库是线上副本，不回写线上）。
 *
 * 说明的写法（中文名都按物品表、技能、装备位、职业的中文名）：
 * {"account":"11111","password":"11111","chars":[
 *   {"name":"测战士","job":"战士","sex":"男","level":40,"gold":1000000,
 *    "map":"3","x":330,"y":330,                                   地方可不写（出生的城）
 *    "worn":["裁决之杖","天魔神甲",{"slot":"左戒指","name":"麻痹戒指"}],   不写位置的自动找能放的空位
 *    "bag":["强效金创药",{"name":"祝福油","count":5}],
 *    "belt":[{"name":"强效金创药","count":50}],
 *    "storage":["屠龙"],                                            仓库的默认页
 *    "shelves":[{"name":"药品","items":[{"name":"强效金创药","count":20}]}],   仓库的自建页（#1961），可不写
 *    "skills":[{"name":"烈火剑法","level":3,"key":1}],
 *    "pkPoints":0}]}
 */
object TestSeed:
  final case class Item(name: String, count: Option[Int] = None, slot: Option[String] = None)
  object Item:
    private val obj: JsonDecoder[Item] = DeriveJsonDecoder.gen
    given JsonDecoder[Item] = JsonDecoder[String].map(n => Item(n)).orElse(obj)

  /** 仓库的一个自建页（#1961） */
  final case class SeedShelf(name: String, items: List[Item] = Nil)
  object SeedShelf:
    given JsonDecoder[SeedShelf] = DeriveJsonDecoder.gen

  final case class Skill(name: String, level: Int = 3, key: Option[Int] = None)
  object Skill:
    given JsonDecoder[Skill] = DeriveJsonDecoder.gen

  final case class Char(
      name: String, job: String, sex: String = "男", level: Int, gold: Long = 0,
      map: Option[String] = None, x: Option[Int] = None, y: Option[Int] = None,
      worn: List[Item] = Nil, bag: List[Item] = Nil, belt: List[Item] = Nil, storage: List[Item] = Nil,
      shelves: List[SeedShelf] = Nil, skills: List[Skill] = Nil, pkPoints: Int = 0
  )
  object Char:
    given JsonDecoder[Char] = DeriveJsonDecoder.gen

  final case class Spec(account: String, password: String, chars: List[Char])
  object Spec:
    given JsonDecoder[Spec] = DeriveJsonDecoder.gen

  val EnvFlag = "MIR_STAGING"

  def run(store: Store, catalog: Catalog, json: String, env: Map[String, String]): Either[String, String] =
    for
      _    <- Either.cond(env.get(EnvFlag).contains("1"), (), s"只给本机测试服用：要设 $EnvFlag=1")
      spec <- json.fromJson[Spec].left.map(e => s"说明写错了：$e")
      _    <- mir.server.store.Accounts.validName(spec.account).left.map(_.message)
      _    <- Either.cond(spec.chars.size <= Characters.MaxPerAccount, (), s"每号最多 ${Characters.MaxPerAccount} 个角色")
      built <- spec.chars.foldLeft[Either[String, List[(CharacterData, List[String])]]](Right(Nil)) { (acc, c) =>
                 acc.flatMap(l => build(catalog, store, c).map(l :+ _))
               }
      accId = resetAccount(store.db, spec.account, spec.password)
      made <- built.foldLeft[Either[String, List[String]]](Right(Nil)) { case (acc, (d, warns)) =>
                acc.flatMap(l => store.chars.create(mir.server.AccountId(accId), d).map(_ => l :+ describe(catalog, d, warns)))
              }
    yield (s"测试账号 ${spec.account}（密码按说明）" :: made).mkString("\n")

  /** 建或重置账号，删掉它原有的角色；返回账号编号。 */
  private def resetAccount(db: Db, name: String, password: String): Long =
    val hash = Passwords.hash(password)
    db.transaction { c =>
      Db.query(c, "SELECT id FROM accounts WHERE name = ? COLLATE NOCASE", name)(_.getLong(1)).headOption match
        case Some(id) =>
          Db.update(c, "UPDATE accounts SET password = ? WHERE id = ?", hash, id)
          Db.update(c, "UPDATE characters SET deleted_at = ? WHERE account_id = ? AND deleted_at IS NULL", System.currentTimeMillis(), id)
          id
        case None =>
          Db.insert(c, "INSERT INTO accounts(name, password, created_at) VALUES (?, ?, ?)", name, hash, System.currentTimeMillis())
    }

  private def build(catalog: Catalog, store: Store, c: Char): Either[String, (CharacterData, List[String])] =
    def where = s"角色「${c.name}」"
    def defOf(i: Item): Either[String, ItemDef] = catalog.item(ItemName(i.name)).toRight(s"$where：物品表里没有「${i.name}」")
    def inst(i: Item): Either[String, ItemInstance] = defOf(i).map { d =>
      val it = Charges.fresh(store.uids.next(), d)
      if ItemKind.stacks(d) then it.copy(count = it.count * i.count.getOrElse(1)) else it
    }
    def all(is: List[Item]): Either[String, List[ItemInstance]] =
      is.foldLeft[Either[String, List[ItemInstance]]](Right(Nil))((acc, i) => acc.flatMap(l => inst(i).map(l :+ _)))
    // 不叠的东西写了 count 就放几件
    def expand(is: List[Item]): Either[String, List[Item]] =
      is.foldLeft[Either[String, List[Item]]](Right(Nil)) { (acc, i) =>
        acc.flatMap(l => defOf(i).map(d => if ItemKind.stacks(d) then l :+ i else l ++ List.fill(i.count.getOrElse(1))(i.copy(count = None))))
      }
    for
      job   <- Job.values.find(_.label == c.job).toRight(s"$where：职业写 战士/法师/道士")
      sex   <- Sex.values.find(_.label == c.sex).toRight(s"$where：性别写 男/女")
      _     <- Characters.validName(c.name).left.map(e => s"$where：$e")
      place <- placeOf(catalog, c)
      worn  <- c.worn.foldLeft[Either[String, Map[EquipSlot, ItemInstance]]](Right(Map.empty)) { (acc, i) =>
                 for
                   m    <- acc
                   d    <- defOf(i)
                   fits  = ItemKind.slots(d.kind)
                   slot <- i.slot match
                             case Some(s) => EquipSlot.values.find(_.label == s).filter(fits.contains)
                                               .toRight(s"$where：「${i.name}」放不进「$s」（能放：${fits.map(_.label).mkString("、")}）")
                             case None    => fits.find(s => !m.contains(s)).toRight(s"$where：「${i.name}」${if fits.isEmpty then "不能穿戴" else "没有空位了"}")
                   it   <- inst(i)
                 yield m + (slot -> it)
               }
      bag   <- expand(c.bag).flatMap(all)
      belt  <- all(c.belt)
      store <- expand(c.storage).flatMap(all)
      paged <- c.shelves.foldLeft[Either[String, List[(String, List[ItemInstance])]]](Right(Nil)) { (acc, sh) =>
                 for
                   l     <- acc
                   name  <- Shelves.name(sh.name, l.map(_._1)).left.map(e => s"$where：仓库页「${sh.name}」：$e")
                   items <- expand(sh.items).flatMap(all)
                 yield l :+ (name -> items)
               }
      _     <- Either.cond(paged.size < Shelves.max, (), s"$where：仓库最多 ${Shelves.max} 页（连默认页）")
      _     <- Either.cond(bag.size <= Capacity.bag, (), s"$where：包裹最多 ${Capacity.bag} 格")
      _     <- Either.cond(belt.size <= Capacity.belt, (), s"$where：快捷栏最多 ${Capacity.belt} 格")
      // 快捷栏和游戏里一样只放药品、卷轴（捆装的药要先拆，12-07 造号时把一捆超级金创药放进了快捷栏）
      _     <- c.belt.find(i => defOf(i).exists(d => !ItemKind.beltable(d.kind))).map(i => s"$where：快捷栏只能放药品和卷轴，「${i.name}」不行").toLeft(())
      skills <- c.skills.foldLeft[Either[String, List[LearnedSkill]]](Right(Nil)) { (acc, s) =>
                  acc.flatMap(l => catalog.skillNamed(s.name).filter(_.job == job)
                    .toRight(s"$where：${job.label}没有技能「${s.name}」").map(d => l :+ LearnedSkill(d.id, s.level, 0, s.key)))
                }
    yield
      val effects = worn.values.flatMap(it => catalog.item(it.name).map(ItemEffects.of(_, it)))
      val stats   = Rules.computeStats(job, c.level, effects, PassiveSkills())
      // 穿不上的照样穿（测试要什么给什么），只提醒
      val warns = worn.values.toList.flatMap(it => catalog.item(it.name).flatMap(d => Wear.refusal(d, c.level, stats, sex).map(r => s"${it.name.value}：$r")))
      val d = CharacterData(
        name = c.name.trim, job = job, sex = sex, hair = 1, level = c.level, exp = Exp.zero, gold = Gold(c.gold.toInt),
        hp = Hp(stats.maxHp), mp = Mp(stats.maxMp), place = place, dir = Dir.Down,
        bag = bag.map(Some(_)).toVector.padTo(Capacity.bag, None),
        belt = belt.map(Some(_)).toVector.padTo(Capacity.belt, None),
        worn = worn, storage = store ++ paged.flatMap(_._2), shelves = paged.map((n, its) => ShelfTag(n, its.map(_.uid))),
        skills = skills, settings = CharSettings(),
        longHitOn = true, wideHitOn = false, pkPoints = c.pkPoints, attackMode = mir.rules.Pk.DefaultAttackMode
      )
      (d, warns)

  private def placeOf(catalog: Catalog, c: Char): Either[String, Place] = (c.map, c.x, c.y) match
    case (None, None, None) => Right(CharacterData.start)
    case (Some(m), Some(x), Some(y)) =>
      catalog.map(MapId(m)).toRight(s"角色「${c.name}」：没有地图 $m").map(_ => Place(MapId(m), Cell(x, y)))
    case _ => Left(s"角色「${c.name}」：map、x、y 要么都写要么都不写")

  private def describe(catalog: Catalog, d: CharacterData, warns: List[String]): String =
    val worn = d.worn.toList.sortBy(_._1.ordinal).map((s, it) => s"${s.label}${it.name.value}").mkString(" ")
    val bag  = d.bag.flatten.map(it => if it.count > 1 then s"${it.name.value}×${it.count}" else it.name.value).mkString(" ")
    val warn = if warns.isEmpty then "" else s"\n    （穿不上但照样穿了：${warns.mkString("；")}）"
    s"  ${d.name}：${d.job.label} ${d.sex.label} ${d.level} 级，金币 ${d.gold.value}，在 ${d.place.map.value} (${d.place.cell.x},${d.place.cell.y})" +
      s"\n    穿：$worn\n    包裹：$bag\n    技能：${d.skills.map(s => s"${catalog.skill(s.id).fold("?")(_.name)}${s.level}级").mkString(" ")}$warn"

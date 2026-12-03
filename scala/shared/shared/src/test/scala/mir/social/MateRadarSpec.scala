package mir.social

import mir.core.*
import mir.model.SocialPrefs
import mir.protocol.*
import mir.tuning.{SocialParams, Tuning}
import mir.view.ViewState
import zio.test.*

/** 队友在哪（#1621）：组队期间到点报全队别人的图和格子，变了才发，离队后页面清掉。 */
object MateRadarSpec extends ZIOSpecDefault:
  private val allow = SocialPrefs(allowGroup = true)
  private val every = Tuning.current.social(SocialParams.matePlacesEveryMs).toLong

  /** 甲建组拉乙、丙，丁不在组里 */
  private def town(): Social =
    val s = Social()
    Seq("甲", "乙", "丙", "丁").foreach(s.online(_, allow))
    val dir = Directory.onlineOnly(n => Some(Seen(n, true)))
    s.handle("甲", SocialCmd.CreateGroup("乙"), dir)
    s.handle("甲", SocialCmd.AddMember("丙"), dir)
    s

  private val far  = MapId("D001")
  private val home = MapId("0")

  private def placesTo(out: Vector[Letter], who: String): Option[List[MatePlace]] =
    out.collectFirst { case Letter(`who`, ServerMsg.MatePlaces(p)) => p }

  def spec = suite("队友位置（#1621）")(
    test("到点给队里每人发别的队员在哪（不含自己，不管同不同图），不在组的人不发") {
      val s     = town()
      val where = Map("甲" -> (home, Cell(300, 300)), "乙" -> (home, Cell(10, 10)), "丙" -> (far, Cell(5, 6)), "丁" -> (home, Cell(1, 1)))
      val out   = s.mateRadar(Millis(0), where.get)
      assertTrue(
        placesTo(out, "甲").contains(List(MatePlace("乙", home, Cell(10, 10)), MatePlace("丙", far, Cell(5, 6)))),
        placesTo(out, "丙").contains(List(MatePlace("甲", home, Cell(300, 300)), MatePlace("乙", home, Cell(10, 10)))),
        placesTo(out, "丁").isEmpty
      )
    },
    test("没到点不查；到点了没变的不发，谁动了就发给看得到他的人；查不到（不在线）的不列") {
      val s     = town()
      var where = Map("甲" -> (home, Cell(1, 1)), "乙" -> (home, Cell(2, 2)), "丙" -> (home, Cell(3, 3)))
      s.mateRadar(Millis(0), where.get)
      var asked = 0
      val early = s.mateRadar(Millis(every - 1), n => { asked += 1; where.get(n) })
      val same  = s.mateRadar(Millis(every), where.get)
      where = where.updated("乙", (far, Cell(9, 9))) - "丙"
      val moved = s.mateRadar(Millis(every * 2), where.get)
      assertTrue(
        early.isEmpty, asked == 0, same.isEmpty,
        placesTo(moved, "甲").contains(List(MatePlace("乙", far, Cell(9, 9)))),
        placesTo(moved, "乙").contains(List(MatePlace("甲", home, Cell(1, 1)))),
        placesTo(moved, "丙").contains(List(MatePlace("甲", home, Cell(1, 1)), MatePlace("乙", far, Cell(9, 9))))
      )
    },
    test("离队再进组马上重发；页面收到新的组队状态只留还在队里的人") {
      val s     = town()
      val where = Map("甲" -> (home, Cell(1, 1)), "乙" -> (home, Cell(2, 2)), "丙" -> (home, Cell(3, 3))).get
      val first = s.mateRadar(Millis(0), where)
      val dir   = Directory.onlineOnly(n => Some(Seen(n, true)))
      val left  = s.handle("甲", SocialCmd.RemoveMember("丙"), dir)
      s.mateRadar(Millis(every), where)
      s.handle("甲", SocialCmd.AddMember("丙"), dir)
      val again = s.mateRadar(Millis(every * 2), where)
      val view  = ViewState().applyAll(first.filter(_.to == "甲").map(_.msg) ++ left.filter(_.to == "甲").map(_.msg))
      assertTrue(
        placesTo(again, "丙").contains(List(MatePlace("甲", home, Cell(1, 1)), MatePlace("乙", home, Cell(2, 2)))),
        view.mates == List(MatePlace("乙", home, Cell(2, 2)))
      )
    }
  )

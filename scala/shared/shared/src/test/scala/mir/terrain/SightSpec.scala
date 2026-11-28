package mir.terrain

import mir.core.*
import zio.test.*

/** 远程出手的视线：中间格有墙就挡住（用户 11-28：弓箭手不隔墙射）。 */
object SightSpec extends ZIOSpecDefault:
  private val open: Cell => Boolean = _ => true
  private def walls(ws: Cell*): Cell => Boolean = c => !ws.contains(c)

  def spec = suite("远程视线")(
    test("中间格：直线、斜线、马步线都不含两端") {
      assertTrue(
        Sight.between(Cell(0, 0), Cell(1, 0)).isEmpty,
        Sight.between(Cell(0, 0), Cell(3, 0)) == List(Cell(1, 0), Cell(2, 0)),
        Sight.between(Cell(5, 5), Cell(2, 2)) == List(Cell(4, 4), Cell(3, 3)),
        Sight.between(Cell(0, 0), Cell(4, 2)) == List(Cell(1, 1), Cell(2, 1), Cell(3, 2)),
        Sight.between(Cell(0, 0), Cell(-2, 6)).size == 5
      )
    },
    test("中间有墙挡住，两端是墙不算；空地上都看得见") {
      assertTrue(
        Sight.clear(Cell(0, 0), Cell(6, 0), open),
        !Sight.clear(Cell(0, 0), Cell(6, 0), walls(Cell(3, 0))),
        Sight.clear(Cell(0, 0), Cell(6, 0), walls(Cell(0, 0), Cell(6, 0), Cell(3, 1))),
        !Sight.clear(Cell(0, 0), Cell(4, 4), walls(Cell(2, 2)))
      )
    }
  )

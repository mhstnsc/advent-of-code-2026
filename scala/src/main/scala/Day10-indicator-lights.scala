import common.Bfs.ExploreCandidate
import common.{Bfs, MainBase, Matrix, Point, Rectangle}

import scala.annotation.tailrec
import scala.math.Ordering.Implicits.infixOrderingOps

abstract class Day10Base extends MainBase(10) {
  def parseInput(inputLines: List[String]): List[Machine] =
    inputLines.map { l =>
      val parts  = l.split(" ")
      val lights = parts(0).drop(1).dropRight(1).map(v => v).toVector
      val presses = parts
        .drop(1)
        .dropRight(1)
        .map { pressComb =>
          pressComb.drop(1).dropRight(1).split(",").map(_.toInt).toVector
        }
        .toVector
      val joltages = parts.last.drop(1).dropRight(1).split(",").map(_.toInt).toVector
      Machine(lights, presses, joltages)
    }

}

case class Machine(
    lights: Vector[Char],
    presses: Vector[Vector[Int]],
    joltages: Vector[Int]
)

private object Day10Problem1 extends Day10Base {
  override def run(inputFile: List[String]): String = {
    val machines = parseInput(inputFile)

    type ShortestPressesStore = Map[Vector[Char], Int]
    type Lights               = Vector[Char]

    def press(l: Lights, press: Vector[Int]): Lights =
      press.foldLeft(l) { case (acc, buttonIdx) =>
        val light = acc(buttonIdx)
        if(light =='.') {
          acc.updated(buttonIdx, '#')
        } else {
          acc.updated(buttonIdx, '.')
        }
      }

    def bfsMachine(machine: Machine): ShortestPressesStore =
      Bfs.bfs[Lights, ShortestPressesStore](
        Map.empty[Vector[Char], Int],
        machine.lights,
        isFound = c => !c.contains('.'),
        record = (c: ExploreCandidate[Lights], store: ShortestPressesStore) =>
          if (c.prev.isEmpty) {
            store.updated(c.current, 0)
          } else {
            store.updated(c.current, store(c.prev.get) + 1)
          },
        next = (c: Lights) => { machine.presses.map(cfg => press(c, cfg)).toList }
      )

    val x = bfsMachine(machines(1))

    println(x)
    ""
  }
}

private object Day10Problem2 extends Day10Base {

  @tailrec
  private def binSearchBy[T, V](l: Vector[T], e: V, min: Int, max: Int)(
      f: T => V
  )(implicit numeric: Numeric[V]): (Int, Boolean) =
    if (min >= max) {
      (min, false)
    } else {
      val mid      = (max + min) / 2
      val midValue = f(l(mid))
      if (midValue == e) {
        (mid, true)
      } else if (midValue < e) {
        binSearchBy(l, e, mid + 1, max)(f)(numeric)
      } else {
        binSearchBy(l, e, min, mid)(f)(numeric)
      }
    }

  case class Line[T](a: Point[T], b: Point[T])(implicit numeric: Numeric[T]) {
    def minCol: T  = numeric.min(a.c, b.c)
    def maxCol: T  = numeric.max(a.c, b.c)
    def minLine: T = numeric.min(a.l, b.l)
    def maxLine: T = numeric.max(a.l, b.l)
  }

  override def run(inputFile: List[String]): String = {
    val points = inputFile.map(_.split(",").map(_.toLong)).map(a => Point[Long](a(0), a(1)))

    val lines = points.sliding(2).map(l => Line(l(0), l(1))).toVector.appended(Line(points.last, points.head))

    val pointsByLine = points.sortBy(_.l).toVector
    val pointsByCol  = points.sortBy(_.c).toVector

    val horizontalLines = lines.filter(e => e.a.l == e.b.l).sortBy(_.a.l)
    val verticalLines   = lines.filter(e => e.a.c == e.b.c).sortBy(_.a.c)

    def computeArea(l: List[Point[Long]]): Long = {
      val num = implicitly[Numeric[Long]]
      num.abs(l(0).l - l(1).l + 1) * num.abs(l(0).c - l(1).c + 1)
    }

    def isOutside(p: Point[Long]): Boolean = {
      // find lines with columns including the column of the point
      val candidateHorizontalsLines = horizontalLines.filter(l => l.minCol <= p.c || p.c <= l.maxCol).sortBy(l => l.a.l)
      val candidateHorizontalsLinesBefore = candidateHorizontalsLines.filter(l => l.a.l < p.l)
      val candidateHorizontalsLinesAfter  = candidateHorizontalsLines.filter(l => l.a.l > p.l)

      val candidateVerticalLines = verticalLines.filter(l => l.minLine <= p.l || p.l <= l.maxLine).sortBy(l => l.a.c)
      val candidateVerticalLinesBefore = candidateVerticalLines.filter(l => l.a.c < p.c)
      val candidateVerticalLinesAfter  = candidateVerticalLines.filter(l => l.a.c > p.c)

      candidateHorizontalsLinesBefore.size == candidateHorizontalsLinesAfter.size &&
      candidateVerticalLinesBefore.size == candidateVerticalLinesAfter.size
    }

    val areas = points.combinations(2).map(l => (l, computeArea(l))).toList

    val sortedAreas = areas.sortBy(v => v._2)(Ordering[Long].reverse)

    println(binSearchBy(Vector(1, 2, 3), 4, 0, 3)(v => v))

    val r = sortedAreas.find { case (pts, area) =>
      val num  = implicitly[Numeric[Long]]
      val minL = num.min(pts(0).l, pts(1).l)
      val maxL = num.max(pts(0).l, pts(1).l)
      val minC = num.min(pts(0).c, pts(1).c)
      val maxC = num.max(pts(0).c, pts(1).c)

      val minLIdx      = binSearchBy(pointsByLine, minL, 0, pointsByLine.length)(_.l)
      val maxLIdx      = binSearchBy(pointsByLine, maxL + 1, 0, pointsByLine.length)(_.l)
      val byLinePoints = pointsByLine.slice(minLIdx._1, maxLIdx._1)

      val minCIdx     = binSearchBy(pointsByCol, minC, 0, pointsByCol.length)(_.c)
      val maxCIdx     = binSearchBy(pointsByCol, maxC + 1, 0, pointsByCol.length)(_.c)
      val byColPoints = pointsByCol.slice(minCIdx._1, maxCIdx._1)

      val containing = byLinePoints.toSet.intersect(byColPoints.toSet).diff(Set(pts: _*)).filter { p =>
        minL < p.l && p.l < maxL && minC < p.c && p.c < maxC
      }

      if (containing.isEmpty) {
        val midL = (maxL + minL) / 2
        val midC = (maxC + minC) / 2

        !isOutside(Point(midL, midC))
      } else {
        false
      }
    }

    r.get._2.toString
  }
}

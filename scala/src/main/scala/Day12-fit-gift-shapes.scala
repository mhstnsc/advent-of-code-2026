import common.Bfs.ExploreCandidate
import common.InputSyntax.InputSyntax
import common.RangeSyntax.RangeOps
import common.{Bfs, Interval, MainBase, Matrix, Point, Rectangle}

import scala.annotation.tailrec
import scala.math.Ordering.Implicits.infixOrderingOps

abstract class Day12Base extends MainBase(12) {

  case class Region(
      l: Int,
      c: Int,
      amounts: Vector[Int]
  ) {
    val surface = l * c
  }

  def parseInput(inputLines: List[String]): (Vector[Matrix[Char]], List[Region]) = {
    val sections = inputLines.splitVertically("")
    val gifts    = sections.dropRight(1)
    val regions  = sections.last

    val giftMatrixes = gifts.zipWithIndex.map { case (l, _) =>
      Matrix.fromList(l.drop(1).map(_.toList))
    }.toVector

    val regionSpecs = regions.map { s =>
      val blocks  = s.split(":").toList
      val lc      = blocks.head.split("x")
      val l       = lc.head.toInt
      val c       = lc.last.toInt
      val amounts = blocks.last.trim.split(" ").map(_.toInt).toVector
      Region(l, c, amounts)
    }

    (giftMatrixes, regionSpecs)
  }

  def combinations(shape: Matrix[Char]): List[Matrix[Char]] = {
    def rotate(shape: Matrix[Char]): List[Matrix[Char]] = {
      val rotations = List(shape, shape.rotateClockwise(90), shape.rotateClockwise(180), shape.rotateClockwise(270))
      rotations
    }

    List(
      shape,
      shape.flipVertical,
      shape.flipHorizontal,
      shape.flipVertical.flipHorizontal
    ).flatMap(rotate).distinct
  }

  class Area(
      data: Matrix[Char]
  ) {
    val free = data.values().count { case (v, _) =>
      v == '.'
    }
    val occupied = data.values().count { case (v, _) =>
      v != '.'
    }
    def isFull(): Boolean = free == 0

    def mergeCombinations(other: Area): List[Area] = {

      ???
    }

    def merge(other: Area, otherPos: Point[Int]): List[Area] = {
      val colsRange = Interval(0, data.numCols()).union(Interval(otherPos.c, otherPos.c + other.data.numCols())).head
      val lineRange = Interval(0, data.numLines()).union(Interval(otherPos.l, otherPos.c + other.data.numLines())).head



      ???
    }
  }
}

private object Day12Problem1 extends Day12Base {
  override def run(inputFile: List[String]): String = {
    val input = parseInput(inputFile)

    val basicCombinations = input._1.flatMap(combinations).distinct

    println(input)
    println(basicCombinations.length)
    ""
  }
}

private object Day12Problem2 extends Day12Base {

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

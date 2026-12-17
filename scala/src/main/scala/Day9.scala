//import common.{MainBase, Matrix, Point, Rectangle}
//
//import scala.annotation.tailrec
//import scala.math.Ordering.Implicits.infixOrderingOps
//
//abstract class Day9Base extends MainBase(9) {}
//
//private object Day9Problem extends Day9Base {
//  val baseCost: Map[Char, BigInt] = List(
//    '|' -> BigInt(2),
//    '-' -> BigInt(3),
//    'F' -> BigInt(5),
//    '7' -> BigInt(7),
//    'L' -> BigInt(11),
//    'J' -> BigInt(13),
//    '#' -> BigInt(0),
//    '.' -> BigInt(0)
//  ).toMap
//
//  val downContinuation  = List('.', 'L', 'J', '|')
//  val upContinuation    = List('.', '7', 'F', '|')
//  val rightContinuation = List('.', 'J', '7', '-')
//  val leftContinuation  = List('.', 'L', 'F', '-')
//
//  val downBlock  = List('x', '-', '7', 'F', '#')
//  val upBlock    = List('x', '-', 'J', 'L', '#')
//  val leftBlock  = List('x', '|', 'J', '7', '#')
//  val rightBlock = List('x', '|', 'F', 'L', '#')
//
//  val downWantsContinuation  = List('|', 'J', 'L')
//  val upWantsContinuation    = List('|', '7', 'F')
//  val rightWantsContinuation = List('-', '7', 'J')
//  val leftWantsContinuation  = List('-', 'F', 'L')
//
//  def computeCost(m: Matrix[Char]): BigInt =
//    m.values()
//      .map { case (v, p) =>
//        baseCost(v) * (BigInt(1) + BigInt(p.l) + 1000 * BigInt(p.c))
//      }
//      .sum
//
//  def deduceOne(m: Matrix[Char], p: Point[Int]): Matrix[Char] =
//    if (m(p) != '.') m
//    else {
//      val upC    = m(p.translate(Point(-1, 0)))
//      val downC  = m(p.translate(Point(1, 0)))
//      val rightC = m(p.translate(Point(0, 1)))
//      val leftC  = m(p.translate(Point(0, -1)))
//      if (
//        (upBlock.contains(upC)
//          && leftBlock.contains(leftC)) ||
//        (
//          rightWantsContinuation.contains(rightC)
//            && downWantsContinuation.contains(downC)
//        )
//      ) {
//        m.updated(p, 'F')
//      } else if (
//        (upBlock.contains(upC)
//          && rightBlock.contains(rightC)) ||
//        (
//          leftWantsContinuation.contains(leftC)
//            && downWantsContinuation.contains(downC)
//        )
//      ) {
//        m.updated(p, '7')
//      } else if (
//        (downBlock.contains(downC)
//          && rightBlock.contains(rightC)) ||
//        (
//          upWantsContinuation.contains(upC)
//            && leftWantsContinuation.contains(leftC)
//        )
//      ) {
//        m.updated(p, 'J')
//      } else if (
//        (downBlock.contains(downC)
//          && leftBlock.contains(leftC)) ||
//        (
//          upWantsContinuation.contains(upC)
//            && rightWantsContinuation.contains(rightC)
//        )
//      ) {
//        m.updated(p, 'L')
//      } else if (
//        ((upWantsContinuation.contains(upC) && downWantsContinuation.contains(downC))) || (
//          leftBlock.contains(leftC)
//            && rightBlock.contains(rightC)
//        )
//      ) {
//        m.updated(p, '|')
//      } else if (
//        (
//          leftWantsContinuation.contains(leftC) && rightWantsContinuation.contains(rightC)
//        ) || (
//          upBlock.contains(upC)
//            && downBlock.contains(downC)
//        )
//      ) {
//        m.updated(p, '-')
//      } else {
//        m
//      }
//    }
//
//  def deduce(m: Matrix[Char]): Matrix[Char] = {
//    val positions = (1 until m.numLines()).flatMap(l => (1 until m.numLines()).map(c => (l, c)))
//
//    val last = positions.foldLeft(m) { case (acc, (l, c)) =>
//      val n = deduceOne(acc, Point(l, c))
////      println(n.toString)
//      n
//    }
//
//    if (last != m) {
//      deduce(last)
//    } else {
//      last
//    }
//  }
//
//  case class Matcher(
//      options: List[Char],
//      t: Point[Int]
//  )
//
//  val leftT = Point(0,-1)
//  val rightT = Point(0, 1)
//  val downT = Point(1,0)
//  val upT = Point(-1,0)
//
//  val followRight = List(
//    'J' -> (Matcher(leftWantsContinuation, leftT), Matcher(downContinuation, downT)),
//    '7' -> (Matcher(leftWantsContinuation, leftT), Matcher(upContinuation, leftT)),
//    '-' -> (Matcher(leftWantsContinuation, leftT), Matcher(leftContinuation, leftT))
//  )
//  val followLeft = List('L' -> (followDown), 'F' -> (followUp), '-' -> (followRight))
//  val followUp   = List('7' -> (followRight), 'F' -> (followLeft), '|' -> (followDown))
//  val followDown = List('L' -> (followLeft), 'J' -> (followRight), '|' -> (followUp))
//
//  def deduceLoop(m: Matrix[Char], countdown: Int): Option[Matrix[Char]] = {
//    val quickDeduced = deduce(m)
//
//    // find first .
//    val firstDot = quickDeduced.values().find(_._1 == '.')
//    if (firstDot.isEmpty) {
//      if (isLoop(quickDeduced, Point(0, 0), Point(1, 0), countdown)) {
//        return Some(quickDeduced)
//      } else {
//        return None
//      }
//    }
//
//    // we need to try all combinations
//    // determine possible continuations
//    val firstDotPoint = firstDot.get._2
//
//    val conditions = followRight
//    val possibilities = conditions.filter {
//      case (c, (before, after)) => before.options.contains(m(firstDotPoint.translate(before.t))) &&
//        after.options.contains(m(firstDotPoint.translate(after.t)))
//    }
//
//
//
//    ???
//  }
//
//  def isLoop(m: Matrix[Char], c: Point[Int], prev: Point[Int], countdown: Int): Boolean = {
//    val currentC = m(c)
//    val n = currentC match {
//      case 'F' => if (prev.c > c.c) c.translate(Point(1, 0)) else c.translate(Point(0, 1))
//      case '7' => if (prev.c < c.c) c.translate(Point(1, 0)) else c.translate(Point(0, -1))
//      case 'L' => if (prev.c > c.c) c.translate(Point(-1, 0)) else c.translate(Point(0, 1))
//      case 'J' => if (prev.c < c.c) c.translate(Point(-1, 0)) else c.translate(Point(0, -1))
//      case '|' => if (prev.l < c.l) c.translate(Point(1, 0)) else c.translate(Point(-1, 0))
//      case '-' => if (prev.c < c.c) c.translate(Point(0, 1)) else c.translate(Point(0, -1))
//    }
//
//    if (n == Point[Int](0, 0) && countdown == 0) {
//      return true
//    }
//
//    if (countdown == 0) {
//      return false
//    }
//
//    isLoop(m, n, c, countdown - 1)
//  }
//
//  override def run(inputFile: List[String]): String = {
//    val inputMatrix = Matrix.fromList(inputFile.map(_.toList))
//
//    computeCost(inputMatrix).toString()
//    val grownInput = inputMatrix.grow('x')
//    val deduced    = deduce(grownInput)
//    println(deduced.toString)
//
//    val shrinked = deduced.shrink()
//    println(shrinked.toString)
//
//    val countdown = shrinked.values().count(_._1 != '#') - 1
//
//    isLoop(shrinked, Point(0, 0), Point(1, 0), countdown).toString
//  }
//}
//
//private object Day9Problem2 extends Day9Base {
//
//  @tailrec
//  private def binSearchBy[T, V](l: Vector[T], e: V, min: Int, max: Int)(
//      f: T => V
//  )(implicit numeric: Numeric[V]): (Int, Boolean) =
//    if (min >= max) {
//      (min, false)
//    } else {
//      val mid      = (max + min) / 2
//      val midValue = f(l(mid))
//      if (midValue == e) {
//        (mid, true)
//      } else if (midValue < e) {
//        binSearchBy(l, e, mid + 1, max)(f)(numeric)
//      } else {
//        binSearchBy(l, e, min, mid)(f)(numeric)
//      }
//    }
//
//  case class Line[T](a: Point[T], b: Point[T])(implicit numeric: Numeric[T]) {
//    def minCol: T  = numeric.min(a.c, b.c)
//    def maxCol: T  = numeric.max(a.c, b.c)
//    def minLine: T = numeric.min(a.l, b.l)
//    def maxLine: T = numeric.max(a.l, b.l)
//  }
//
//  override def run(inputFile: List[String]): String = {
//    val points = inputFile.map(_.split(",").map(_.toLong)).map(a => Point[Long](a(0), a(1)))
//
//    val lines = points.sliding(2).map(l => Line(l(0), l(1))).toVector.appended(Line(points.last, points.head))
//
//    val pointsByLine = points.sortBy(_.l).toVector
//    val pointsByCol  = points.sortBy(_.c).toVector
//
//    val horizontalLines = lines.filter(e => e.a.l == e.b.l).sortBy(_.a.l)
//    val verticalLines   = lines.filter(e => e.a.c == e.b.c).sortBy(_.a.c)
//
//    def computeArea(l: List[Point[Long]]): Long = {
//      val num = implicitly[Numeric[Long]]
//      num.abs(l(0).l - l(1).l + 1) * num.abs(l(0).c - l(1).c + 1)
//    }
//
//    def isOutside(p: Point[Long]): Boolean = {
//      // find lines with columns including the column of the point
//      val candidateHorizontalsLines = horizontalLines.filter(l => l.minCol <= p.c || p.c <= l.maxCol).sortBy(l => l.a.l)
//      val candidateHorizontalsLinesBefore = candidateHorizontalsLines.filter(l => l.a.l < p.l)
//      val candidateHorizontalsLinesAfter  = candidateHorizontalsLines.filter(l => l.a.l > p.l)
//
//      val candidateVerticalLines = verticalLines.filter(l => l.minLine <= p.l || p.l <= l.maxLine).sortBy(l => l.a.c)
//      val candidateVerticalLinesBefore = candidateVerticalLines.filter(l => l.a.c < p.c)
//      val candidateVerticalLinesAfter  = candidateVerticalLines.filter(l => l.a.c > p.c)
//
//      candidateHorizontalsLinesBefore.size == candidateHorizontalsLinesAfter.size &&
//      candidateVerticalLinesBefore.size == candidateVerticalLinesAfter.size
//    }
//
//    val areas = points.combinations(2).map(l => (l, computeArea(l))).toList
//
//    val sortedAreas = areas.sortBy(v => v._2)(Ordering[Long].reverse)
//
//    println(binSearchBy(Vector(1, 2, 3), 4, 0, 3)(v => v))
//
//    val r = sortedAreas.find { case (pts, area) =>
//      val num  = implicitly[Numeric[Long]]
//      val minL = num.min(pts(0).l, pts(1).l)
//      val maxL = num.max(pts(0).l, pts(1).l)
//      val minC = num.min(pts(0).c, pts(1).c)
//      val maxC = num.max(pts(0).c, pts(1).c)
//
//      val minLIdx      = binSearchBy(pointsByLine, minL, 0, pointsByLine.length)(_.l)
//      val maxLIdx      = binSearchBy(pointsByLine, maxL + 1, 0, pointsByLine.length)(_.l)
//      val byLinePoints = pointsByLine.slice(minLIdx._1, maxLIdx._1)
//
//      val minCIdx     = binSearchBy(pointsByCol, minC, 0, pointsByCol.length)(_.c)
//      val maxCIdx     = binSearchBy(pointsByCol, maxC + 1, 0, pointsByCol.length)(_.c)
//      val byColPoints = pointsByCol.slice(minCIdx._1, maxCIdx._1)
//
//      val containing = byLinePoints.toSet.intersect(byColPoints.toSet).diff(Set(pts: _*)).filter { p =>
//        minL < p.l && p.l < maxL && minC < p.c && p.c < maxC
//      }
//
//      if (containing.isEmpty) {
//        val midL = (maxL + minL) / 2
//        val midC = (maxC + minC) / 2
//
//        !isOutside(Point(midL, midC))
//      } else {
//        false
//      }
//    }
//
//    r.get._2.toString
//  }
//}

package common

import common.RangeSyntax.RangeOps

import scala.collection.immutable.Range

case class OpenInterval(start: Option[BigInt], end: Option[BigInt])

case class Interval(start: Long, length: Long) {
  def end: Long         = start + length
  def isEmpty: Boolean  = length == 0
  def nonEmpty: Boolean = length > 0

  require(length >= 0)

  override def toString: String = s"[$start, $end)"
}

object Interval {
  implicit val orderingRange: Ordering[Interval] = (x: Interval, y: Interval) =>
    if (x.end - 1L < y.start)
      -1
    else if (x.start < y.start) {
      -1
    } else if (x.start == y.start)
      if (x.end < y.end) -1 else if (x.end == y.end) 0 else 1
    else 1

  def fromInclusiveBounds(a: Int, b: Int): Interval =
    if (a > b) fromInclusiveBounds(b, a)
    else Interval(a, b - a + 1)

  def fromSortedList(l: Vector[Int]): List[Interval] = {
    if(l.length == 1) {
      List(Interval(l(0), 1))
    } else {
      case class State(startIdx: Int, result: List[Interval]) {
        def getresult(): List[Interval] = {
          if(startIdx < l.size) {
            result.appended(Interval(l(startIdx), l.size - startIdx))
          } else{
            result
          }
        }
      }
      val finalState = l.drop(1).zipWithIndex.foldLeft(State(0, List.empty)) {
        case (acc, (v, idx)) =>
          val trueIdx = idx + 1
          if(l(trueIdx-1) + 1 == v) {
            acc
          } else {
            State(trueIdx, acc.result.appended(Interval(l(acc.startIdx), trueIdx+1-acc.startIdx)))
          }
      }
      val r = finalState.getresult()
      println(s"result fromSortedList: $l -> $r")
      r
    }
  }

  def compact(intervals: List[Interval]): List[Interval] = {
    val intervalsVector = intervals.toVector
    if(intervals.size <=1) {
      intervals
    } else {
      val r = intervalsVector.foldLeft(Vector.empty[Interval]) {
        case (acc, v) => v.union(acc)
      }.toList
      println(s"compact $intervals -> $r")
      r
    }
  }
}


object RangeSyntax {

//  implicit val ord: Ordering[Interval] = Ordering[Interval] {
//    def compare(x: Interval, y: Interval): Int = {
//      Ordering[Long].compare(x.start, y.start)
//    }
//  }

  implicit class RangeOps(a: Interval) {
    def intersect(b: Interval): Option[Interval] =
      if (a.start <= b.start) {
        if (a.end <= b.start) {
          None
        } else {
          Some(Interval(b.start, Math.min(a.end - b.start, b.length)))
        }
      } else {
        b.intersect(a)
      }

    def substract(b: Interval): Vector[Interval] = {
      val common = a.intersect(b)
      common
        .map(c => Vector(Interval(a.start, c.start - a.start), Interval(c.end, a.end - c.end)).filter(_.length > 0))
        .getOrElse(Vector(a))
    }

    def union(b: Interval): Vector[Interval] = {
      val common = a.intersect(b)
      common.map { c =>
        Vector(Interval(Math.min(a.start, b.start), a.length + b.length - c.length))
      }.getOrElse(Vector(a, b).sorted)
    }

    // integrate an interval into a vector
    def union(r: Vector[Interval]): Vector[Interval] = {
      val sortedR = r.appended(a).sorted(Interval.orderingRange)
      sortedR.foldLeft(Vector.empty[Interval]) { case (acc, v) =>
        acc.dropRight(1) ++ acc.lastOption.map(_.union(v)).getOrElse(Vector(v))
      }
    }
  }
}

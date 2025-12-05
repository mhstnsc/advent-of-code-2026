import Day5Problem1.parseInput
import common.InputSyntax.InputSyntax
import common.{Interval, MainBase}
import common.RangeSyntax.RangeOps

abstract class Day5Base extends MainBase(5) {}

private object Day5Problem1 extends Day5Base {
  def parseInput(value: List[String]): (List[Interval], List[Long]) = {
    val chunks = value.splitVertically("")
    val fresh = chunks.head.map {
      v =>
        val bounds = v.split("-").map(_.toLong)
        Interval(bounds(0), bounds(1) - bounds(0) + 1)
    }
    val availableIds = chunks(1).map {
      v => v.toLong
    }
    (fresh, availableIds)
  }

  override def run(inputFile: List[String]): String = {
    val input = parseInput(inputFile)

    val fresh = input._1
    val availableIds = input._2

    val availableSet = Set(availableIds)

    val freshAndAvailable = availableIds.filter {
      v => fresh.exists {
        i => i.start <= v && i.end >= v
      }
    }
    freshAndAvailable.length.toString
  }
}

private object Day5Problem2 extends Day5Base {
  def parseInput(value: List[String]): (List[Interval], List[Long]) = {
    val chunks = value.splitVertically("")
    val fresh = chunks.head.map {
      v =>
        val bounds = v.split("-").map(_.toLong)
        Interval(bounds(0), bounds(1) - bounds(0) + 1)
    }
    val availableIds = chunks(1).map {
      v => v.toLong
    }
    (fresh, availableIds)
  }

  override def run(inputFile: List[String]): String = {
    val input = parseInput(inputFile)

    val fresh = input._1

    val r = fresh.drop(1).foldLeft[Vector[Interval]](Vector(fresh.head)) {
      case (acc, i) =>
        val r = i.union(acc)
        r
    }

    r.map(_.length).sum.toString
  }
}

import common.InputSyntax.InputSyntax
import common.{Interval, MainBase}

abstract class Day3Base extends MainBase(3) {}

private object Day3Problem1 extends Day3Base {
  def parseInput(value: List[String]): List[List[Int]] =
    value.map(s => s.map(c => c - '0').toList)


  override def run(inputFile: List[String]): String = {
    val input = parseInput(inputFile)

    val sel = input.map {
      bank =>
        val oneMax = bank.dropRight(1).max(Ordering.Int)
        val oneMaxIndex = bank.indexOf(oneMax)
        val secondMax = bank.drop(oneMaxIndex+1).max(Ordering.Int)
        println(oneMax * 10 + secondMax)
        oneMax * 10 + secondMax
    }

    sel.sum.toString
  }
}

private object Day3Problem2 extends Day3Base {
  def parseInput(value: List[String]): List[List[Int]] =
    value.map(s => s.map(c => c - '0').toList)


  override def run(inputFile: List[String]): String = {
    val input = parseInput(inputFile)

    case class State(remaining: List[Int], selected: List[Int])

    val sel = input.map {
      bank =>
        Range(0, 12).foldLeft(State(bank, Nil)) {
          case (State(remaining, selected), digitIdx) =>
            val oneMax = remaining.dropRight(12-digitIdx -1).max(Ordering.Int)
            val oneMaxIndex = remaining.indexOf(oneMax)
            val remainingUpdated = remaining.drop(oneMaxIndex+1)
            val selectedUpdated = selected.appended(oneMax)
            println(BigInt(selectedUpdated.map(v => v.toString).mkString))
            State(remainingUpdated, selectedUpdated)
        }
    }

    sel.map { v => BigInt(v.selected.map(v => v.toString).mkString)}.sum.toString
  }
}

import common.MainBase

abstract class Day3Base extends MainBase(3) {}

private object Day3Problem1 extends Day3Base {
  def parseInput(value: List[String]): List[List[Int]] =
    value.map(s => s.map(c => c - '0').toList)


  override def run(inputFile: List[String]): String = {
    val input = parseInput(inputFile)

    ???
  }
}

private object Day3Problem2 extends Day3Base {
  def parseInput(value: List[String]): List[List[Int]] =
    value.map(s => s.map(c => c - '0').toList)


  override def run(inputFile: List[String]): String = {
    val input = parseInput(inputFile)

    ???
  }
}

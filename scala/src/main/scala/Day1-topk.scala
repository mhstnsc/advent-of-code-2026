import common.MainBase

case class Rotation(dir: Int, amount: Int)

abstract class Day1Base extends MainBase(1) {}

private object Day1Problem1 extends Day1Base {
  def parseInput(value: List[String]): List[Int] =
    value.map(_.toInt)
  override def run(inputFile: List[String]): String = {
    val input = parseInput(inputFile)

    val x = input
      .groupMapReduce(v => v)(_ => 1) { case (a, b) => a + b }
      .toList
      .sortBy{ case (k,v) => v}
      .take(3)
      .map(_._1)
      .fold(1) { case (a, b) =>
        a * b
      }
    x.toString
  }
}

private object Day1Problem2 extends Day1Base {
  def parseInput(value: List[String]): List[Int] =
    value.map(_.toInt)
  override def run(inputFile: List[String]): String = {
    val input = parseInput(inputFile)

    val x = input
      .groupMapReduce(v => v)(_ => 1) { case (a, b) => a + b }
      .toList
      .sortBy{ case (k,v) => v}(Ordering[Int].reverse)
      .take(3)
      .map(_._1)
      .fold(1) { case (a, b) =>
        a * b
      }
    x.toString
  }
}

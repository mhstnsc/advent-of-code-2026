import common.InputSyntax.InputSyntax
import common.{Interval, MainBase}

case class Rotation(dir: Int, amount: Int)

abstract class Day1Base extends MainBase(1) {
}



private object Day1Problem1 extends Day1Base {
  def parseInput(value: List[String]): List[Rotation] = {
    val re =  "([LR])([0-9]+)".r

    value
      .map {
        case re(dirC, amountS) => Rotation(if (dirC == "L") -1 else 1, amountS.toInt)
      }
  }
  override def run(inputFile: List[String]): String = {
    val input = parseInput(inputFile)


    val result = input.foldLeft[List[Int]](List(50))((result, rotation) => result ++ List((result.last + rotation.dir * rotation.amount + 100) % 100))
    result.count(v => v == 0).toString
  }
}


private object Day1Problem2 extends Day1Base {
  def parseInput(value: List[String]): List[Rotation] = {
    val re =  "([LR])([0-9]+)".r

    value
      .map {
        case re(dirC, amountS) => Rotation(if (dirC == "L") -1 else 1, amountS.toInt)
      }
  }

  def compute(currentPos: Int, rotation: Rotation): (Int, Int) = {
    val times = rotation.amount / 100
    val remainingAmount = rotation.amount % 100
    val nextPos = (currentPos + rotation.dir * remainingAmount + 100) % 100

    val addOne = if((rotation.dir < 0 && nextPos > currentPos && nextPos != 0 && currentPos != 0)
      || (rotation.dir >0 && nextPos < currentPos && nextPos !=0 && currentPos != 0)) 1 else 0
    require(nextPos >= 0 && nextPos <= 99)
    val removeOne = if(nextPos == 0 && remainingAmount == 0) 1 else 0
    (nextPos, times + addOne - removeOne)
  }

  override def run(inputFile: List[String]): String = {
    val input = parseInput(inputFile)

    val result = input.foldLeft[List[(Int, Int)]](List((50, 0)))(
      (result, rotation) => {
        val v = compute(result.last._1, rotation)
        result ++ List(
          v
        )
      }
    )

    (result.count(v => v._1 == 0) + result.map(v=>v._2).sum).toString
  }
}

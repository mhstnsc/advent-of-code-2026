import common.InputSyntax.InputSyntax
import common.{MainBase, Matrix}

abstract class Day6Base extends MainBase(6) {}

private object Day6Problem1 extends Day6Base {
  def parseInput(value: List[String]): (Matrix[BigInt], List[Char]) = {
    val numbers = value.dropRight(1)
    val ops     = value.last

    val matrix = Matrix.fromList(numbers.map(v => v.split(" +").filter(v => !v.trim.isEmpty).map(BigInt(_)).toList))
    matrix.transpose()

    (matrix.transpose(), ops.split(" +").map(_.head).toList)
  }

  override def run(inputFile: List[String]): String = {
    val input = parseInput(inputFile)

    val x = input._1.data.zip(input._2).map { case (v, op) =>
      op match {
        case '+' => v.foldLeft(BigInt(0)) { case (acc, v) => acc + v }
        case '*' => v.foldRight(BigInt(1)) { case (acc, v) => acc * v }
      }
    }

    x.sum.toString()
  }
}

private object Day6Problem2 extends Day6Base {
  override def run(inputFile: List[String]): String = {
    val numbers = inputFile.dropRight(1)
    val ops = inputFile.last.split(" +").map(_.head).toList

    val matrix = Matrix.fromList(numbers.map(v => v.toList)).transpose()


    val groups = matrix.data.map(v => v.mkString.trim).toList.splitVertically("")

    val numberGroups = groups.map(_.map(BigInt(_)))
    val x = numberGroups.zip(ops).map { case (l, op) =>
      op match {
        case '+' => l.foldLeft(BigInt(0)) { case (acc, v) => acc + v }
        case '*' => l.foldRight(BigInt(1)) { case (acc, v) => acc * v }
      }
    }
    x.sum.toString()
  }
}

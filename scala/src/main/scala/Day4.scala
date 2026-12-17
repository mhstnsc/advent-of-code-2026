import common.{MainBase, Matrix, Point}

import scala.annotation.tailrec

abstract class Day4Base extends MainBase(4) {}

private object Day4Problem1 extends Day4Base {
  def parseInput(value: List[String]): List[String] =
    List(value.mkString(""))

  def findInstruction(s: String): String = {
    def findInstructionImpl(size: Int): String = {
      val slides = s.sliding(size, size).toList
      val result = slides.foldLeft("?".repeat(size)) {
        case (a, v) => {
          val x = a.take(v.length).zip(v).map {
            case (a, b) => if (a != '?' && b != '?' && a != b) {
              '.'
            } else if (a == '?' && b != '?') {
              b
            } else if (a != '?' && b == '?') {
              a
            } else {
              a
            }
          }.mkString("") + a.drop(v.length)
          x
        }
      }

      if(result.contains('.')) {
        findInstructionImpl(size + 1)
      } else {
        result
      }
    }
    findInstructionImpl(1)
  }

  override def run(inputFile: List[String]): String = {
    val input = parseInput(inputFile)
    print(input)
    val instructions = input.map {
      v => findInstruction(v)
    }
    println(instructions)
    instructions.map(_.length).sum.toString
  }
}

private object Day4Problem2 extends Day4Base {
  def parseInput(value: List[String]): List[List[Int]] =
    value.map(
      s => s.map(
        c => if(c== '@') 1 else 0
      ).toList
    )


  override def run(inputFile: List[String]): String = {
    val input = parseInput(inputFile)

    val matrix = Matrix.fromList(input)
    val neighbours = List(
      Point(-1,-1),
      Point(-1,0),
      Point(-1,1),
      Point(0,-1),
      Point(0,1),
      Point(1,-1),
      Point(1,0),
      Point(1,1),
    )

    var count : Int = 0

    @tailrec
    def explore(matrix: Matrix[Int]): Unit = {
      val newMatrix = matrix.map {
        case (v, l, c) =>
          if(v == 1) {
            val countNeighbours = matrix.neighbours(neighbours, Point(l,c)).count {
              case (v, _) => v == 1
            }
            if(countNeighbours < 4) {
              count+=1
              0
            } else {
              1
            }
          }
          else {
            0
          }
      }

      if(newMatrix != matrix) {
        explore(newMatrix)
      }
    }

    explore(matrix)

    count.toString
  }
}

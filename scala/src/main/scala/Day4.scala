import common.InputSyntax.InputSyntax
import common.{Interval, MainBase, Matrix, Point}

import scala.annotation.tailrec

abstract class Day4Base extends MainBase(4) {}

private object Day4Problem1 extends Day4Base {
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

    val r = matrix.mapWithNeighbours(neighbours, {
      case (v, p, n) =>
        if (v == 1) {
          val rollCount =  n.count { case (v, pn) => v == 1}
          rollCount < 4
        } else false
    })

    r.values().count { case (v, p) => v}.toString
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

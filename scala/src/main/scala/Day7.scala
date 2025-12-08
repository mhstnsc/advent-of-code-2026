import common.{MainBase, Matrix, Point}

abstract class Day7Base extends MainBase(7) {}

private object Day7Problem1 extends Day7Base {
  override def run(inputFile: List[String]): String = {
    val matrix = Matrix.fromList(inputFile.map(v => v.toList))

    val start = matrix.find(_ == 'S').head

    def split(beams: Set[Int], found: List[Point[Int]], line: Int): List[Point[Int]] =
      if (line == matrix.numLines()) {
        found
      } else {
        val currentLine = matrix.data(line)
        println(found)
        println(Range(0, matrix.numCols()).map(idx => if (beams.contains(idx)) '|' else '.').mkString)
        println(currentLine.mkString)
        val beamsUpdated: Set[Int] = beams.flatMap { v =>
          if (currentLine(v) == '^') {
            Vector(v - 1, v + 1).filter(v => v >= 0 && v < matrix.numCols())
          } else {
            Vector(v)
          }
        }

        val foundUpdated = beams.toList.flatMap { v =>
          if (currentLine(v) == '^') {
            Vector(Point(line, v))
          } else {
            Vector()
          }
        }

        split(beamsUpdated, found ++ foundUpdated, line + 1)
      }

    val splitColumns = split(Set(start.c), List(), 1).distinct
    print(splitColumns.map(v => v.translate(Point(1, 1))))
    (splitColumns.length).toString
  }
}

private object Day7Problem2 extends Day7Base {

  override def run(inputFile: List[String]): String = {
    val matrix = Matrix.fromList(inputFile.map(v => v.toList))

    val start = matrix.find(_ == 'S').head

    case class Beam(c: Int, multiplier: Long)

    def split(beams: List[Beam], found: List[Point[Int]], line: Int): List[Beam] = {
      println(beams.sortBy(_.c).map(v => s"${v.c}(${v.multiplier})"))

      if (line == matrix.numLines()) {
        beams
      } else {
        val currentLine = matrix.data(line)
        //        println(found)
        //        println(Range(0,matrix.numCols()).map(idx => if(beams.contains(idx)) '|' else '.').mkString)
                println(currentLine.mkString)
        val beamsUpdated: List[Beam] = beams.flatMap { v =>
          if (currentLine(v.c) == '^') {
            Vector(Beam(v.c - 1, v.multiplier), Beam(v.c + 1, v.multiplier)).filter(b =>
              b.c >= 0 && b.c < matrix.numCols()
            )
          } else {
            Vector(v)
          }
        }.groupMapReduce(b => b.c)(_.multiplier)((a, b) => a + b).map { case (k, v) =>
          Beam(k, v)
        }.toList

        split(beamsUpdated, found, line + 1)
      }
    }

    val splitColumns: List[Beam] = split(List(Beam(start.c, 1L)), List(), 1)
    splitColumns.map(_.multiplier).sum.toString
  }
}

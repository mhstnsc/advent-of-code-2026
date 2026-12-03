import common.{MainBase, Matrix, Point, Rectangle}

abstract class Day3Base extends MainBase(3) {}

private object Day3Problem1 extends Day3Base {
  def parseInput(value: List[String]): Matrix[Char] =
    Matrix.fromList(value.map(_.toList))


  override def run(inputFile: List[String]): String = {
    val input = parseInput(inputFile)

    print(input.toString)

    val rectangles = for {
      y <- 0 until input.numLines()-1
      x <- 0 until input.numCols()-1
      if input(y)(x) == '#'
      rightX <- x + 1 until input.numCols()
      if input(y)(rightX) == '#'
      bottomY = y + rightX - x
      if bottomY < input.numLines()
//      bottomY <- y + 1 until input.numLines()
      if input(bottomY)(x) == '#'
      if input(bottomY)(rightX) == '#'
    } yield {
      Rectangle(Point(y,x), Point(bottomY, rightX))
    }

    print(rectangles)

    rectangles.length.toString
  }
}

private object Day3Problem2 extends Day3Base {
  def parseInput(value: List[String]): Matrix[Char] =
    Matrix.fromList(value.map(_.toList))


  override def run(inputFile: List[String]): String = {
    val input = parseInput(inputFile)

    val rectangles = for {
      y <- 0 until input.numLines()-1
      x <- 0 until input.numCols()-1
      if input(y)(x) == '#'
      topRightY <- y until input.numLines()
      topRightX <- x + 1 until input.numCols()
      if input(topRightY)(topRightX) == '#'
      dx = topRightX - x
      dy = topRightY - y
      bottomRightX = topRightX - dy
      bottomRightY = topRightY + dx
      bottomLeftY = y + dx
      bottomLeftX = x - dy
      if input.isInside(Point(bottomRightY, bottomRightX))
      if input.isInside(Point(bottomLeftY, bottomLeftX))
      if input(bottomRightY)(bottomRightX) == '#'
      if input(bottomLeftY)(bottomLeftX)== '#'
    } yield {
      1
    }

    print(rectangles)

    rectangles.length.toString
  }
}

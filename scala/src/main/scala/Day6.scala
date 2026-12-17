import common.InputSyntax.InputSyntax
import common.SetListSyntax.SetSyntax
import common.{Bfs, MainBase, Matrix, Point}

import java.nio.file.{Files, Paths}

abstract class Day6Base extends MainBase(6) {
  def parseInput(value: List[String]): Map[Int,Set[Int]] = {
    value.foldLeft(Map.empty[Int,Set[Int]]) {
      case (m, line) => {
        val rels = line.split("-")
        val dsts = rels(1).split(",").map(_.toInt)
        val src = rels(0).toInt
        dsts.foldLeft(m) {
          case (m, v) => m.updatedWith(src){
            s => s.map(_ + v).orElse(Some(Set.from(List(v))))
          }.updatedWith(v) {
            s => s.map(_ + src).orElse(Some(Set.from(List(src))))
          }
        }
      }
    }
  }
}

private object Day6Problem1 extends Day6Base {
  def exploreDiagonal(start: Int, input: Map[Int, Set[Int]], width: Int): Set[Int] = {
    val h = Bfs.bfs[Int, Map[Int,Int]](
      Map.empty[Int, Int],
      start,
      _ => false,
      (c, h) => h.updated(c.current, c.prev.map(p => h(p) + 1).getOrElse(1)),
      c => input(c).toList
    )

    val d = h.filter {
      case (n, d) => d == width
    }.keys.toSet
    println(start + " diagonal:" + d.toList.sorted + " : " + d.toList.length)
    d
  }


  override def run(inputFile: List[String]): String = {
    val input = parseInput(inputFile)
    val line = input.keys.max
    val width = math.sqrt(line).toInt
    // find the corners
    val corners = input.filter {
      case (_, vals) => vals.size == 2
    }.keys.toList

    assert(corners.length == 4)

    val diagonals = corners.map(v => exploreDiagonal(v, input, width))

    val midpoint =  diagonals.drop(1).foldLeft(diagonals(0)) {
      case (a, v) => a.intersect(v)
    }

    midpoint.toString()
  }
}

private object Day6Problem2 extends Day6Base {

  def findDistance(fromId: Int, toId: Int, relations: Map[Int, Set[Int]]): Int = {
    val h = Bfs.bfs[Int, Map[Int,Int]](
      Map.empty[Int, Int],
      fromId,
      _ == toId,
      (c, h) => c.prev.map(prev => h.updated(c.current, prev)).getOrElse(h),
      c => relations(c).toList
    )

    def solutionChain(h: Map[Int,Int], c: Int, sol: List[Int]): List[Int] = {
      val next = h.get(c)
      if(next.isEmpty) sol
      else {
        solutionChain(h, next.get, sol.appended(next.get))
      }
    }

    val sol = solutionChain(h, toId, List.empty[Int])
    sol.length
  }

  def expandDistance(anchor: Point[Int], distance: Int): Set[Point[Int]] = {
    // there are 4 ways
    val directions = List(
      Point(1,1), Point(1,-1), Point(-1,-1), Point(-1,1)
    )
    val startPoint = List(
      anchor.translate(Point(-distance, 0)),
      anchor.translate(Point(0, distance)),
      anchor.translate(Point(distance, 0)),
      anchor.translate(Point(0, -distance)),
    )

    val expandedSides = startPoint.zip(directions).map {
      case (s, dir) => {
        for {
          i <- 0 until distance
        } yield s.translate(Point(dir.l * i, dir.c * i))
      }.toSet
    }

    expandedSides.foldUnion()
  }



  override def run(inputFile: List[String]): String = {
    val input = parseInput(inputFile)

    def computePossibilities(targetId: Int, anchors: Map[Int, Point[Int]], debugFilename: String): Set[Point[Int]] = {
      val printMatrix = Matrix.filled(100,100,'.')

      val anchorIds = anchors.keySet

      val anchorDistances: Map[Int, Int] = anchorIds.map(a => a -> findDistance(a, targetId, input)).toMap
      println(anchorDistances)

      val anchorCircles = anchors.map {
        case (id, p) => expandDistance(p, anchorDistances(id))
      }.toList

      val m = anchorCircles.zipWithIndex.foldLeft(printMatrix) {
        case (acc, (anchorCircle, _)) => anchorCircle.foldLeft(acc) {
          case (m, p) => if(m.isInside(p)) m.updated(p.l, p.c, '0') else m
        }
      }
      Files.writeString(Paths.get(debugFilename), m.toString)
      val common = anchorCircles.foldIntersect()
      println(s"for $targetId: $common")
      common
    }

    // find the corners
    val corners = input.filter {
      case (_, vals) => vals.size == 2
    }.keys.toList

    assert(corners.length == 4)

    val anchors = List(1->Point(47,30), 2->Point(29, 59), 3->Point(56,35)).toMap

    val cornerPossibilities = corners.map {
      c => c -> computePossibilities(c, anchors, s"debug-corner-${c}.txt")
    }

    def isSquare(points: List[Point[Int]]): Boolean = {
      val byLine = points.groupBy(_.l)

      byLine.size == 2 &&
        !byLine.view.values.exists(_.size != 2) &&
        !byLine.view.values.map(l => math.abs(l(0).c - l(1).c)).exists(v => v != math.abs(byLine.keySet.toVector(0) - byLine.keySet.toVector(1)))
    }

    val squares = for {
      c1 <- cornerPossibilities(0)._2
      c2 <- cornerPossibilities(1)._2
      c3 <- cornerPossibilities(2)._2
      c4 <- cornerPossibilities(3)._2
      if isSquare(List(c1,c2,c3,c4))
    } yield List(
      cornerPossibilities(0)._1 -> c1,
      cornerPossibilities(1)._1 -> c2,
      cornerPossibilities(2)._1 -> c3,
      cornerPossibilities(3)._1 -> c4
    )

    println(s"Corners: $squares")

    val anchorsEx = anchors ++ squares.head
    val dest = 2026

    computePossibilities(dest, anchorsEx, "result").toString()
  }
}

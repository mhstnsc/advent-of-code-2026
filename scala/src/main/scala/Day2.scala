import common.GroupSyntax.InputSyntax
import common.MainBase

import scala.annotation.tailrec

abstract class Day2Base extends MainBase(2) {

  val pattern: Vector[(Char, Int)] = "roygbvroygbv".toVector.zipWithIndex
  val patternSize = 6

}

private object Day2Problem1 extends Day2Base {
  def parseInput(value: List[String]): List[Char] =
    value.head.toList

  case class Travel(ppos: Int, traveled: Int)

  def findNext(nextC: Char, travel: Travel): Travel = {
    val newppos = pattern.drop(travel.ppos + 1).find { case (c, _) => c == nextC }.get._2

    val r = Travel(newppos % patternSize, travel.traveled + newppos - travel.ppos)
    println(r.toString)
    r
  }

  override def run(inputFile: List[String]): String = {
    val input = parseInput(inputFile).toVector

    val travel = Travel(0, 0)
    val finalTrave = input.foldLeft(travel) { case (a, c) =>
      findNext(c, a)
    }
    finalTrave.toString
  }
}

private object Day2Problem2 extends Day2Base {
  def parseInput(value: List[String]): List[Char] =
    value.head.toList

  case class Travel(ppos: Int, traveled: Int, remainingInput: Map[Char, Int])

  @tailrec
  private def exploreAll(travel: Travel): Travel = {
    val nextTravel = exploreNext(travel)
    if(nextTravel.remainingInput.isEmpty) nextTravel
    else exploreAll(nextTravel)
  }

  private def exploreNext(travel: Travel): Travel =
    travel.remainingInput.keys.map(c => findNext(c, travel)).maxBy(t => t.traveled)

  private def findNext(nextC: Char, travel: Travel): Travel = {
    val newppos = pattern.drop(travel.ppos + 1).find { case (c, _) => c == nextC }.get._2
    val nextremaining = travel.remainingInput.updatedWith(nextC) { e =>
      e.map(v => v - 1).filter(_ > 0)
    }
    val r = Travel(newppos % 6, travel.traveled + newppos - travel.ppos, nextremaining)
    println(r.toString)
    r
  }

  override def run(inputFile: List[String]): String = {
    val input = parseInput(inputFile).toVector

    val initialRemaining = input.toList.groupAndCount()
    val travel           = Travel(0, 0, initialRemaining)
    val finalTrave = exploreAll(travel)
    finalTrave.toString
  }
}

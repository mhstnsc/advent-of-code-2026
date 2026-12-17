import common.InputSyntax.InputSyntax
import common.RangeSyntax.RangeOps
import common.{Interval, MainBase}

import scala.annotation.tailrec

abstract class Day5Base extends MainBase(5) {
  sealed trait Op
  case class Digit(value: Int)           extends Op
  case class Mul(value: Int)             extends Op
  case class Div(value: Int)             extends Op
  case class Replace(from: Int, to: Int) extends Op
  case class Octal()                     extends Op
  case class Bksp()                      extends Op

  def parseInput(value: List[String]): List[Op] = {
    val numberre  = "\\[([0-9]+)]".r
    val mulre     = "\\[\\*([0-9]+)]".r
    val divre     = "\\[/([0-9]+)]".r
    val replacere = "\\[([0-9]+)->([0-9]+)]".r
    value(0)
      .split(" ")
      .map {
        case "[bksp]"            => Bksp()
        case "[oct]"             => Octal()
        case numberre(d)         => Digit(d.toInt)
        case mulre(d)            => Mul(d.toInt)
        case divre(d)            => Div(d.toInt)
        case replacere(from, to) => Replace(from.toInt, to.toInt)
      }
      .toList
  }

  def computeOne(a: Int, o: Op): Int =
    o match {
      case Digit(value) =>
        if (a == 0) {
          value
        } else {
          a * 10 + value
        }
      case Mul(m)            => a * m
      case Div(m)            => a / m
      case Replace(from, to) => a.toString.replace(from.toString, to.toString).toInt
      case Octal()           => a.toOctalString.toInt
      case Bksp()            => a / 10
    }
}

private object Day5Problem1 extends Day5Base {
  def compute(seq: List[Op]): Int =
    seq.zipWithIndex.foldLeft(0) { case (a, (o, i)) =>
      computeOne(a, o)
    }

  override def run(inputFile: List[String]): String = {
    val input = parseInput(inputFile)

    val input2 = input ++ input ++ input

    val numbers =
      (input2.combinations(3).flatMap(_.permutations) ++ input2.combinations(2).flatMap(_.permutations) ++ input2.map(
        List(_)
      )).map { variant =>
        (variant, compute(variant))
      }.toList.distinctBy(_._2).sortBy(_._2)

    numbers.foreach { case (l, i) =>
      println(i + ": " + l)
    }

    numbers.map(_._2).sum.toString
  }
}

private object Day5Problem2 extends Day5Base {
  override def run(inputFile: List[String]): String = {
    val input = parseInput(inputFile)

    def impl(seqValues: Vector[Op], totalValue: Int, seen: Set[Int]): Set[Int] = {
      println(seqValues)
      val newFound = input.foldLeft(seen) { case (a, op) =>
        val computed = computeOne(totalValue, op)
        if (computed > 9999) {
          a
        } else {
          if (a.contains(computed)) {
            a
          } else {
            impl(seqValues.appended(op), computed, a + computed)
          }
        }
      }
      newFound
    }

    val r = impl(Vector.empty[Op], 0, Set[Int](0))
    r.sum.toString
  }
}

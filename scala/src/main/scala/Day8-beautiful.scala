import Day8Problem1.inputParse
import common.{MainBase, Matrix}

import scala.annotation.tailrec

abstract class Day8Base extends MainBase(8) {}

private object Day8Problem1 extends Day8Base {
  def inputParse(input: List[String]): (String, Int, Int) =
    input.map(_.split(": ")) match {
      case List(a, b, c) => (a(1), b(1).toInt, c(1).toInt)
    }

  override def run(inputFile: List[String]): String = {
    val points = inputParse(inputFile)

    val seed   = points._1
    val length = points._3
    val stop   = points._2

    def append(base: Vector[Char], current: Int, increment: Int): Vector[Char] = {
      println(base + " current: " + current + "inc: " + increment)
      if (base.length > stop + length) {
        base
      } else {
        val newBase = base ++ (base.slice(current, current + increment).reverse)
        append(newBase, current + 1, increment + 1)
      }
    }

    val source = append(seed.toVector, 0, 1)

    source.slice(stop - 1, stop - 1 + length).mkString
  }
}


private object Day8Problem2 extends Day8Base {

  case class Range(
                    start: BigInt,
                    rootStart: BigInt,
                  ) {
    def length(): BigInt = rootStart + 1
  }

  def find(tbl: Vector[Range], i: BigInt): Range = {
    def findImpl(l: Int, h: Int): Range = {
      if(l >= h) {
        throw new Exception(s"not found: $i")
      } else {
        val mid = (h + l)/2
        val midV = tbl(mid)
        if (i < midV.start) {
          findImpl(l, mid)
        } else {
          if (i >= midV.start && i < midV.start + midV.length()) {
            midV
          } else {
            findImpl(mid+1, h)
          }
        }

      }
    }
    findImpl(0, tbl.length)
  }

  def buildTbl(k: BigInt, tail: BigInt, until: BigInt, acc: Vector[Range]): Vector[Range] = {
    if(tail >= until) {
      acc
    } else {
      val newE = Range(tail + k, k)
      val newAcc = acc.appended(newE)
      buildTbl(k + 1, tail + k, until, newAcc)
    }
  }

  def inputParse(input: List[String]): (String, Int, Int) =
    input.map(_.split(": ")) match {
      case List(a, b, c) => (a(1), b(1).toInt, c(1).toInt)
    }



  override def run(inputFile: List[String]): String = {
    val points = inputParse(inputFile)
    val seed   = points._1
    val passwdLength = points._3
    val passwdStart   = points._2

    val offset = BigInt("100000000000000")

    val tbl = buildTbl(0, seed.length, offset + passwdStart + passwdLength, Vector.empty)

    def resolveChar(idx: BigInt): Char = {
      if(idx < seed.length) {
        seed(idx.toInt)
      } else {
        val range = find(tbl, idx)
        val d = idx - range.start
        val sourceIdx = range.length()-1 + range.length()-1 - d
        resolveChar(sourceIdx)
      }
    }

    {
      for {
        idx <- 0 until passwdLength
      } yield {
        val resolved = resolveChar(idx + passwdStart-1 + offset)
        resolved
      }
    }.mkString
  }
}

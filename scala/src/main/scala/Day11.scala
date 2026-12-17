import common.Bfs.ExploreCandidate
import common.{Bfs, Interval, MainBase, Matrix, OpenInterval, Point, Rectangle}

import scala.annotation.tailrec
import scala.collection.parallel.CollectionConverters.ImmutableIterableIsParallelizable
import scala.collection.parallel.ParSet
import scala.math.Ordering.Implicits.infixOrderingOps

abstract class Day11Base extends MainBase(11) {

  case class Statement(
      factorAcc: Int,
      constant: BigInt,
      condSign: Option[Char],
      condValue: Option[BigInt]
  ) {
    def execute(acc: BigInt): BigInt = {

      if(condSign.nonEmpty) {
        condSign.filter {
          case '>' => acc > condValue.get
          case '<' => acc < condValue.get
        }.map {
          _ => acc * factorAcc + constant
        }.getOrElse(
          acc
        )
      } else {
        acc * factorAcc + constant
      }
    }

    def executeInv(acc2: BigInt): List[BigInt] = {
      val acc1 = (acc2 - constant) * factorAcc
      // now evaluate condition

      if(condSign.nonEmpty) {
        val acc1Filter = condSign.filter {
          case '>' => acc1 > condValue.get
          case '<' => acc1 < condValue.get
        }.map(_ => acc1)
        val acc2Filter = condSign.filter {
          case '>' => acc2 <= condValue.get
          case '<' => acc2 >= condValue.get
        }.map(_ => acc2)
        List(acc1Filter, acc2Filter).flatten
      } else {
        List(acc1)
      }
    }
    def executeInvInterval(acc2: Interval): List[Interval] = {
      val acc1Start = executeInv(acc2.start)
      val acc1End = executeInv(acc2.end)
      // now evaluate condition

      if(acc1Start.length != 1 || acc1End.length != 1) {
        // not a bijection so scan the interval
        println(s"Not a bijection for :$acc2 -> $acc1Start, $acc1End")
        val expansion = {
          for {
            v <- acc2.start until acc2.end
          } yield {
            val r = executeInv(v)
            println(s"executing inverse for $v -> $r")
            r
          }
        }.flatten.map(_.toInt).toVector.sorted

        Interval.fromSortedList(expansion)
      } else {
        println(s"Bijection for :$acc2 -> $acc1Start, $acc1End")
        val acc1Interval: Interval = Interval.fromInclusiveBounds(acc1Start.head.toInt, acc1End.head.toInt)
        List(acc1Interval)
      }
    }

  }
  def parseInput(inputLines: List[String]): List[Statement] = {
    inputLines.map {
      l =>
        val expr = l.split(" = ")(1)
        val exprere = "(acc|-?[0-9]+) ([+\\-]) (acc|-?[0-9]+)(?: if acc ([<>]) (-?[0-9]+))?".r

        expr match {
          case exprere(firstOp, op, secondOp, null, null) => {
            val opFactor = if(op == "+") 1 else -1
            val factorAcc = if(firstOp == "acc") 1 else opFactor
            val constant = if(firstOp != "acc") BigInt(firstOp) else BigInt(secondOp) * opFactor
            Statement(factorAcc, constant, None, None)
          }
          case exprere(firstOp, op, secondOp, condSign, condValueStr) => {
            val opFactor = if(op == "+") 1 else -1
            val factorAcc = if(firstOp == "acc") 1 else opFactor
            val constant = if(firstOp != "acc") BigInt(firstOp) else BigInt(secondOp) * opFactor
            val condSignChar = condSign.head
            val condValue = BigInt(condValueStr)
            Statement(factorAcc, constant, Some(condSignChar), Some(condValue))
          }
        }
    }
  }

}

private object Day11Problem1 extends Day11Base {
  override def run(inputFile: List[String]): String = {
    val stmts = parseInput(inputFile)

    val acc: BigInt = 2026

    stmts.foldLeft(acc) {
      case (acc, st) => st.execute(acc)
    }.toString()
  }
}

private object Day11Problem2 extends Day11Base {

  override def run(inputFile: List[String]): String = {
    val sts = parseInput(inputFile).reverse.toVector

    val start = 2026

    def walk(sts: Vector[Statement], input: BigInt): Set[BigInt] = {
      if(sts.isEmpty) {
        Set(input)
      }
      else {
        val st = sts.head
        val results = st.executeInv(input)

        val output = results.par.map(v => walk(sts.drop(1), v)).foldLeft(Set[BigInt]()) { case (acc,v) => acc.union(v)}
        output
      }
    }

    @tailrec
    def walkBreathFirst(idx: Int, accResult: ParSet[BigInt]): ParSet[BigInt] = {
      println(f"idx: ${idx}, resultSize: ${accResult.size}, range: [${accResult.min}, ${accResult.max}], rangeoverload: ${accResult.max - accResult.min+1} vs ${accResult.size}")
      if(accResult.size < 20)
        println(f"result: ${accResult.toList.sorted}")
      if(idx >= sts.length) {
        accResult
      } else {
        val e = sts(idx)
        val newResult = accResult.par.flatMap(v => e.executeInv(v))
        walkBreathFirst(idx + 1, newResult)
      }
    }

    @tailrec
    def walkBreathFirstIntervals(idx: Int, accResult: List[Interval]): Long = {
      if(accResult.size < 20)
        println(f"result: ${accResult.sorted}")
      if(idx >= sts.length) {
        accResult.map(_.length).sum
      } else {
        val e = sts(idx)
        val newResult = accResult.flatMap(v => e.executeInvInterval(v))
        val foldedResult = Interval.compact(newResult)
        walkBreathFirstIntervals(idx + 1, foldedResult)
      }
    }

    walkBreathFirstIntervals(0, List(Interval(start,1))).toString
  }
}

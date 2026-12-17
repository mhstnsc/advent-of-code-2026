import Day7Problem1.parseInput
import common.{MainBase, Matrix, Point}

import scala.annotation.tailrec

abstract class Day7Base extends MainBase(7) {

  sealed trait Node {
    def name: String
    def coeficients(): Map[String, BigInt]
  }
  case class Between(name: String, left: String, right: String) extends Node {
    override def coeficients(): Map[String, BigInt] =
      Map(
        name  -> 2,
        left  -> -1,
        right -> -1
      )
  }
  case class At(name: String, l: Int, col: Int) extends Node {
    override def coeficients(): Map[String, BigInt] =
      Map(
        name   -> 1,
        "line" -> -l,
        "col"  -> -col
      )
  }
  case class Rel(name: String, dl: Int, dc: Int, from: String) extends Node {
    override def coeficients(): Map[String, BigInt] =
      Map(
        name   -> 1,
        from   -> -1,
        "line" -> -dl,
        "col"  -> -dc
      )
  }
  def parseInput(input: List[String]): List[Node] = {
    val atre      = "([A-Z]+) is at ([0-9]+),([0-9]+)".r
    val betweenre = "([A-Z]+) is between ([A-Z]+) and ([A-Z]+)".r
    val relre     = "([A-Z]+) is ([+\\-][0-9]+),([+\\-][0-9]+) from ([A-Z]+)".r

    input.flatMap {
      case atre(name, l, c)             => List(At(name, l.toInt, c.toInt))
      case betweenre(name, left, right) => List(Between(name, left, right))
      case relre(name, dl, dc, from)    => List(Rel(name, dl.toInt, dc.toInt, from))
    }
  }
}

private object Day7Problem1 extends Day7Base {

  def resolve(node: String, input: Map[String, Node], resolved: Map[String, Point[Int]]): Map[String, Point[Int]] = {
    val op = input(node)

    if (resolved.contains(node)) {
      return resolved
    }

    op match {
      case At(name, l, col) => resolved.updated(name, Point[Int](l, col))
      case Rel(name, dl, dc, from) =>
        val fromresolved =
          if (resolved.contains(from)) resolved
          else {
            val resolvedFrom = resolve(from, input, resolved)
            resolvedFrom
          }
        val frompos = fromresolved(from)
        val nodepos = frompos.translate(Point(dl, dc))
        fromresolved.updated(name, nodepos)
      case Between(name, left, right) =>
        val leftresolved =
          if (resolved.contains(left)) resolved
          else {
            val resolvedFrom = resolve(left, input, resolved)
            resolvedFrom
          }
        val rightresolved =
          if (leftresolved.contains(right)) leftresolved
          else {
            val resolvedFrom = resolve(right, input, leftresolved)
            resolvedFrom
          }

        val leftp  = rightresolved(left)
        val rightp = rightresolved(right)

        val thisp = Point[Int]((leftp.l + rightp.l) / 2, (leftp.c + rightp.c) / 2)
        rightresolved.updated(name, thisp)
    }
  }

  override def run(inputFile: List[String]): String = {
    val input = parseInput(inputFile).map(v => (v.name, v)).toMap

    val start = "SHOVEL"

    val resolved = resolve(start, input, Map.empty)
    resolved(start).toString
  }
}

private object Day7Problem2 extends Day7Base {

  @tailrec
  def resolve(equations: Vector[Map[String, BigInt]], find: String): Point[BigInt] = {
    // find equations with same symbol and then reduce them
    val symbols = equations
      .flatMap(_.view.filterKeys(k => k != "line" && k != "col").keySet.map(v => (v, 1)))
      .groupBy(_._1)
      .view
      .mapValues(_.size)
      .toMap
      .filter(v => v._2 > 1)

//    println(symbols)

    if (symbols.isEmpty) {
      // there must be that the resulting equation contains only X, line , col and can be solved
      val e     = equations.find(_.contains(find)).get
      val xcoef = e(find)
      println(e)
      assert(e.size == 3)
      val l = e("line")
      val c = e("col")

      Point(-l / xcoef, -c / xcoef)
    } else {
      // we still have symbols to reduce, find 2 equations
      val symbol = symbols.head._1
      assert(symbol != "X")

      println(f"Reducing: $symbol of equations: ${equations.size}")

      val symbolEquationsAll = equations.zipWithIndex.filter { case (v, _) =>
        v.contains(symbol)
      }

      val referenceE = symbolEquationsAll.head
      println(f"reference: ${referenceE}")
      val firstCoef = if (referenceE._1(symbol) < 0) -referenceE._1(symbol) else referenceE._1(symbol)

      val remainingEquations = symbolEquationsAll.drop(1)

      val newSecondEquations = remainingEquations.map { case (secondEquation, idx) =>
        println(f"second: ${secondEquation}")

        val secondCoef = if (secondEquation(symbol) < 0) -secondEquation(symbol) else secondEquation(symbol)

        val secondSign = if (referenceE._1(symbol) * secondEquation(symbol) < 0) 1 else -1

        val firstequationprepared  = referenceE._1.view.mapValues(v => v * secondCoef).toMap
        val secondequationprepared = secondEquation.view.mapValues(v => v * firstCoef * secondSign).toMap
//          println(firstequationprepared)
//          println(secondequationprepared)
        val unionsymbols = referenceE._1.keySet.union(secondEquation.keySet)
        val newEquation = unionsymbols.map { symbol =>
          symbol -> (firstequationprepared.getOrElse(symbol, BigInt(0)) + secondequationprepared.getOrElse(symbol, BigInt(0)))
        }.filter(_._2 != BigInt(0)).toMap

        println(newEquation)

        assert(!newEquation.contains(symbol))
        (newEquation, idx)
      }
      val newEquations = newSecondEquations
        .foldLeft(equations) { case (acc, (e, idx)) =>
          acc.patch(idx, List(e), 1)
        }
        .patch(referenceE._2, Nil, 1)
      resolve(newEquations, find)
    }
  }

  override def run(inputFile: List[String]): String = {
    val input = parseInput(inputFile)

    val find      = "X"
    val equations = input.map(_.coeficients()).toVector

    resolve(equations, find).toString
  }
}

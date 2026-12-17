package common

import scala.annotation.tailrec
import scala.math.Numeric.Implicits.infixNumericOps
//import common.MathSyntax.MathSyntax
import scala.math.Ordering.Implicits._

class BranchAndBound[Node, Cost] {

  case class NodeAndCost(node: Node, cost: Cost)

  case class History(
      links: Map[Node, Node],
      totalCost: Map[Node, Cost]
  )

  def search(
      expand: Node => List[NodeAndCost],
      estimateToSolution: Node => Cost,
      isSolution: Node => Boolean
  )(implicit num: Numeric[Cost]): (NodeAndCost, History) = {
    case class Candidate(
        node: Node,
        estimatedCost: Cost,
        spentCost: Cost
    ) {
      def totalCost = estimatedCost + spentCost
    }

    implicit val ord: Ordering[Candidate] = Ordering.by { v =>
      num.plus(v.estimatedCost, v.spentCost)
    }

    def impl(candidates: Heap[Candidate], best: Option[NodeAndCost]): NodeAndCost =
      if (candidates.isEmpty()) {
        best.get
      } else {
        val c = candidates.head()

        if (isSolution(c.node)) {
          val newBest = best.map { currentBest =>
            if (currentBest.cost > c.totalCost) NodeAndCost(c.node, c.totalCost) else currentBest
          }.orElse(Some(NodeAndCost(c.node, c.totalCost)))
          impl(candidates.pop(), newBest)
        } else {
          val succ = expand(c.node).map { v =>
            Candidate(v.node, v.cost + c.spentCost, estimateToSolution(v.node))
          }

          val candidateSuccessors = best.map { best =>
            succ.filter(s => s.totalCost < best.cost)
          }.getOrElse(succ)

          val newHeap = candidateSuccessors.foldLeft(candidates.pop()) { case (h, s) =>
            h.push(s)
          }

          impl(newHeap, best)
        }
      }

    val solution = impl(Heap.empty[Candidate](), None)
//    (solution, history)

    ???
  }
}

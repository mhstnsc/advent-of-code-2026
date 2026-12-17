import common.BranchAndBound
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class BranchAndBoundTest extends AnyFlatSpec with Matchers {
  it should "find solution" in {
    val bb = new BranchAndBound[String, Int]()

    val expand = Map(
      "m" -> List(bb.NodeAndCost("n", 10),bb.NodeAndCost("l", 1)),
      "n" -> List("z"),
      "p" -> List("s"),
    )
    bb.search(
      expand = c => {

      }
    )
  }
}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class BfsTest extends AnyFlatSpec with Matchers {
  it should "traverse tree" in {
    val graph = Map(
      0 -> List(1, 3),
      1 -> List(2, 3),
      2 -> List(),
      3 -> List(0, 4),
      4 -> List(10)
    )

    val r = common.Bfs.bfs[Int, List[Int]](
      List(),
      0,
      v => v == 10,
      (v, hs) => hs.appended(v.current),
      v => graph(v)
    )

    r shouldBe (List(0, 1, 3, 2, 4, 10))
  }
}

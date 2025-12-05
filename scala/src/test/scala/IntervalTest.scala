import common.Interval
import common.RangeSyntax.RangeOps
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class IntervalTest extends AnyFlatSpec with Matchers {
  it should "end property" in {
    Interval(1, 4).end shouldBe (5)
  }

  it should "isEmpty & nonEmpty" in {
    Interval(1, 4).isEmpty shouldBe (false)
    Interval(1, 0).isEmpty shouldBe (true)
    Interval(1, 4).nonEmpty shouldBe (true)
    Interval(1, 0).nonEmpty shouldBe (false)
  }

  it should "sorting - non overlapping" in {
    val a = Interval(1, 4)
    val b = Interval(5, 10)
    List(a, b).sorted(Interval.orderingRange) shouldBe (List(a, b))
    List(b, a).sorted(Interval.orderingRange) shouldBe (List(a, b))
  }

  it should "sorting - overlapping" in {
    val a = Interval(1, 4)
    val b = Interval(2, 10)
    List(a, b).sorted(Interval.orderingRange) shouldBe (List(a, b))
    List(b, a).sorted(Interval.orderingRange) shouldBe (List(a, b))
  }

  it should "sorting - included" in {
    val a = Interval(1, 100)
    val b = Interval(2, 10)
    List(a, b).sorted(Interval.orderingRange) shouldBe (List(a, b))
    List(b, a).sorted(Interval.orderingRange) shouldBe (List(a, b))
  }

  it should "sorting - same start" in {
    val a = Interval(1, 10)
    val b = Interval(1, 100)
    List(a, b).sorted(Interval.orderingRange) shouldBe (List(a, b))
    List(b, a).sorted(Interval.orderingRange) shouldBe (List(a, b))
  }

  it should "sorting - same end" in {
    val a = Interval(1, 100)
    val b = Interval(2, 99)
    List(a, b).sorted(Interval.orderingRange) shouldBe (List(a, b))
    List(b, a).sorted(Interval.orderingRange) shouldBe (List(a, b))
  }

  it should "intersect - interval" in {
    val a = Interval(1, 100)
    val sameEnd = Interval(2, 99)
    val sameStart = Interval(1, 10)
    val overlapping1 = Interval(50, 100)
    val overlapping2 = Interval(0, 50)
    val disjuct = Interval(200,100)
    a.intersect(sameEnd) shouldBe Some(Interval(2,99))
    a.intersect(sameStart) shouldBe Some(sameStart)
    a.intersect(overlapping1) shouldBe Some(Interval(50,51))
    a.intersect(overlapping2) shouldBe Some(Interval(1, 49))
    a.intersect(disjuct) shouldBe None
  }
}

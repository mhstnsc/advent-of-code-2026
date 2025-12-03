import common.Interval
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class Day1Test extends AnyFlatSpec with Matchers {
  it should "smoke" in {
//    Day1Problem2.compute(50, Rotation(1, 50)) shouldBe((0, 0))
//    Day1Problem2.compute(50, Rotation(1, 51)) shouldBe((1, 1))
//    Day1Problem2.compute(50, Rotation(1, 49)) shouldBe((99, 0))
//    Day1Problem2.compute(50, Rotation(-1, 50)) shouldBe((0, 0))
//    Day1Problem2.compute(50, Rotation(-1, 49)) shouldBe((1, 0))
//    Day1Problem2.compute(50, Rotation(-1, 51)) shouldBe((99, 1))
//
//    Day1Problem2.compute(0, Rotation(1, 110)) shouldBe((10, 1))
//    Day1Problem2.compute(0, Rotation(-1, 110)) shouldBe((90, 1))
//
//    Day1Problem2.compute(1, Rotation(1, 110)) shouldBe((11, 1))
//    Day1Problem2.compute(1, Rotation(-1, 110)) shouldBe((91, 2))
//
//    Day1Problem2.compute(99, Rotation(1, 110)) shouldBe((9, 2))
//    Day1Problem2.compute(99, Rotation(-1, 110)) shouldBe((89, 1))

    Day1Problem2.compute(1, Rotation(1, 199)) shouldBe((0, 1))
    Day1Problem2.compute(99, Rotation(-1, 199)) shouldBe((0, 1))

  }
}

import common.Heap
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class HeapTest extends AnyFlatSpec with Matchers {
  it should "push" in {
    Heap.empty[Int].push(4).push(2).push(10).push(5) shouldBe(Heap(Vector(2,4,5,10)))
  }
  it should "head" in {
    Heap.empty[Int].push(4).push(2).head() shouldBe(2)
  }
  it should "pop" in {
    Heap.empty[Int].push(4).push(2).pop() shouldBe(Heap(Vector(4)))
  }
}
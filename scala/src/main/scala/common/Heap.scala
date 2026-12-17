package common

case class Heap[Value](values: Vector[Value]) {
  def push(v: Value)(implicit ord: Ordering[Value]): Heap[Value] = {
    val sr = values.search(v)
    Heap[Value](values.patch(sr.insertionPoint, List(v), 0))
  }

//  def push(newvalues: Iterable[Value])(implicit ord: Ordering[Value]): Heap[Value] = {
//    newvalues.foldLeft(this) {
//      case (acc, v) =>
//        val sr = values.search(v)
//        Heap[Value](acc.values.patch(sr.insertionPoint, List(v), 0))
//    }
//  }

  def head(): Value =
    values(0)

  def isEmpty(): Boolean = values.isEmpty

  def pop(): Heap[Value] =
    Heap(values.drop(1))
}

object Heap {
  def empty[Value](): Heap[Value] = Heap(Vector.empty)
}

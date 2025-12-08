package common

import scala.math.Ordering.Implicits.infixOrderingOps

case class Rectangle[T](topLeft: Point[T], bottomRight: Point[T])(implicit numeric: Numeric[T]) {
  def contains(p: Point[T]): Boolean =
    p.l >= topLeft.l && p.l < bottomRight.l && p.c >= topLeft.c && p.c < bottomRight.c
}

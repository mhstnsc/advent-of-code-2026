package common

import scala.math.Numeric.Implicits.infixNumericOps

// d from depth or z
// l from lines or y-axis
// c from column or x-axis
case class Point3D[T](l: T, c: T, d: T)(implicit num: Numeric[T]) {
  override def toString: String =
    s"[$l,$c,$d]"

  // rotate trigonometrical around the axes where
  // - C to the right
  // - L to down
  // - D going doen left(or towards viewer
  def rotateOneAxis(dl: T, dc: T, dd: T): Point3D[T] ={
    if (dl != num.zero) {
      val rotatedPoint = rotateOneAxis(Point(c, d), dl)
      Point3D[T](l, rotatedPoint.l, rotatedPoint.c)
    } else if (dc != num.zero) {
      val rotatedPoint = rotateOneAxis(Point(d, l), dc)
      Point3D[T](rotatedPoint.c, c, rotatedPoint.l)
    } else if (dd != num.zero) {
      val rotatedPoint = rotateOneAxis(Point(l, c), dd)
      Point3D[T](rotatedPoint.l, rotatedPoint.c, d)
    } else this
  }


  // rotates into trigonometrical way around the axis(right hand way)
  // the l axis is Y going down
  // the c axis is X going right
  private def rotateOneAxis(point: Point[T], amount: T): Point[T] =
    if (amount == num.zero) point
    else if (amount == num.fromInt(1) || amount == num.fromInt(-3)) Point(-point.c, point.l)
    else if (amount == num.fromInt(2) || amount == num.fromInt(-2)) Point(-point.l, -point.c)
    else if (amount == num.fromInt(3) || amount == num.fromInt(-1)) Point(point.c, -point.l)
    else throw new Exception(s"amount not supported $amount")

  def translate(dl: T, dc: T, dd: T): Point3D[T] =
    Point3D[T](l + dl, c + dc, d + dd)
  def translate(increment: Point3D[T]): Point3D[T] =
    Point3D[T](l + increment.l, c + increment.c, d + increment.d)

  def rotateAroundPoint(center: Point3D[T], dl: T, dc: T, dd: T): Point3D[T] =
    translate(-center.l, -center.c, -center.d)
      .rotateOneAxis(dl, dc, dd)
      .translate(center.l, center.c, center.d)
}

object Point3D {
  def zero[T](implicit num: Numeric[T]): Point3D[T] = Point3D[T](num.zero, num.zero, num.zero)

}
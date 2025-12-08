package common
import Numeric.Implicits._

case class Point[T](l: T, c: T)(implicit num: Numeric[T]) {
  override def toString: String =
    s"[$l,$c]"

  def manhattan(p: Point[T]): T =
    (p.l - l).abs + (p.c - c).abs

  def translate(p: Point[T]): Point[T] =
    Point(l + p.l, c + p.c)
}

object Point {
  def fromList[T](l: List[T])(implicit num: Numeric[T]): Point[T] = Point[T](l(0), l(1))
}
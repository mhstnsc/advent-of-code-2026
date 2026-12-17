package common

object MathSyntax {
  implicit class MathSyntax[T](input: T) {
    def >(b: T)(implicit num: Numeric[T]): Boolean = {
      num.gt(input, b)
    }
    def <(b: T)(implicit num: Numeric[T]): Boolean = {
      num.lt(input, b)
    }
  }
}
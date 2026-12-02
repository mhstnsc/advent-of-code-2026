package common

object GroupSyntax {
  implicit class InputSyntax[T](input: Iterable[T]) {
    def groupAndCount(): Map[T, Int] =
      input.to(Iterable).groupMapReduce(v => v)(_ => 1)((a, b) => a + b)
  }
}

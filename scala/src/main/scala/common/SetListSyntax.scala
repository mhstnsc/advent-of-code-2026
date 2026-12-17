package common

object SetListSyntax {
  implicit class SetSyntax[T](input: List[Set[T]]) {
    def foldIntersect(): Set[T] =
      if (input.size <= 1) input.headOption.getOrElse(Set.empty[T])
      else {
        input.drop(1).foldLeft(input.head) { case (acc, v) =>
          acc.intersect(v)
        }
      }
    def foldUnion(): Set[T] = {
      input.foldLeft(Set.empty[T]) {
        case (acc, v) => acc.union(v)
      }
    }
  }
}

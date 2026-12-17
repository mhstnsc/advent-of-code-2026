package common

object Dfs {
  def dfs[Node, History](
    isSolution: (Node, History) -> Boolean,
    children: Node -> List[Node],
    record: (Node, History) -> History,
    history: History): History = {

    case class ExploreCandidate(
      node: Node, 
      h: History
    )
    
    case class State {
      toExplore: List[ExploreCandidate],
      visited: Set[Node],
    }
    
    @tailrec
    def impl(state: State): State = {
      if(state.toExplore.isEmpty()) state
      else {
        val c = state.toExplore.head
        if(isSolution(c.node, c.history)) {
          c.h
        }
        else {
          val next = children(c.node).filter(v => !state.visited.contains(v))
          impl(State(state.toExplore.drop(1).prepend(next), state.visited + c.node, record(c.node,c.h)))
        }
      }
    }

    impl(State(List.empty, Set.empty)).history
  }
}

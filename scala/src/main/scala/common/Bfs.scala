package common
import scala.annotation.tailrec

object Bfs {
  case class ExploreCandidate[Candidate](current: Candidate, prev: Option[Candidate])

  def bfs[Candidate, HistoryStore](
      historyStore: HistoryStore,
      start: Candidate,
      isFound: Candidate => Boolean,
      record: (ExploreCandidate[Candidate], HistoryStore) => HistoryStore,
      next: Candidate => List[Candidate]
  ): HistoryStore =
    bfsImpl(
      Vector(ExploreCandidate(start, None)),
      explorationSet = Set(start),
      historyStore,
      isFound,
      record,
      next
    )

  @tailrec
  private def bfsImpl[Candidate, HistoryStore](
      explorationQueue: Vector[ExploreCandidate[Candidate]],
      explorationSet: Set[Candidate],
      historyStore: HistoryStore,
      isFound: Candidate => Boolean,
      record: (ExploreCandidate[Candidate], HistoryStore) => HistoryStore,
      next: Candidate => List[Candidate]
  ): HistoryStore =
    if (explorationQueue.isEmpty) {
      throw new Exception("We did not reach destination")
    } else {
      val current        = explorationQueue.head
      val updatedHistory = record(current, historyStore)

      if (isFound(current.current)) {
        updatedHistory
      } else {
        val newNodes = next(current.current)
          .filter(v => !explorationSet.contains(v))
          .map(v => ExploreCandidate(v, Some(current.current)))

        val updatedExplorationQueue = (explorationQueue ++ newNodes.toVector).drop(1)
        val updatedExplorationSet   = explorationSet ++ newNodes.map(_.current)

        bfsImpl(updatedExplorationQueue, updatedExplorationSet, updatedHistory, isFound, record, next)
      }
    }
}

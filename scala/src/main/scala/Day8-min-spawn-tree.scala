import common.{MainBase, Matrix}

import scala.annotation.tailrec

abstract class Day8Base extends MainBase(8) {}

case class Point3D(x: Long, y: Long, z: Long)
case class Edge(a: Point3D, b: Point3D) {
  val distance: Double = math.sqrt((a.x - b.x) * (a.x - b.x) + (a.y - b.y) * (a.y - b.y) + (a.z - b.z) * (a.z - b.z))
}

private object Day8Problem1 extends Day8Base {
  def fromList(l: List[Long]) = Point3D(l(0), l(1), l(2))

  override def run(inputFile: List[String]): String = {
    val points = inputFile.map(v => fromList(v.split(",").map(_.toLong).toList))

    val numIterations = 1000

    val edges = points.combinations(2).toList.map(l => Edge(l(0), l(1)))

    val sortedEdges = edges.sortBy(e => e.distance).toVector

    case class State(
        pointToGroup: Map[Point3D, Int],
        nextGroupId: Int,
        groupToPoints: Map[Int, Set[Point3D]],
        numJunctions: Int,
        nextEdgeIdx: Int
    ) {
      override def toString: String = {
        val a = pointToGroup.map(_.toString()).toList.mkString("\n")
        val b = groupToPoints.map(_.toString()).toList.mkString("\n")
        s"--pointToGroup\n$a\n--groupToPoints\n$b"
      }
    }

    val initState = State(Map.empty, 0, Map.empty.withDefault(_ => Set.empty), 0, 0)

    @tailrec
    def iterate1000(state: State): State =
      if (state.numJunctions == numIterations) {
        state
      } else {
        println(state.nextEdgeIdx)
        val edgeCandidate = sortedEdges(state.nextEdgeIdx)
//        println(s"${edgeCandidate}")

        val aGroup = state.pointToGroup.get(edgeCandidate.a)
        val bGroup = state.pointToGroup.get(edgeCandidate.b)

        val newState = (aGroup, bGroup) match {
          case (None, None) =>
            val pointToGroupUpdated = state.pointToGroup
              .updated(edgeCandidate.a, state.nextGroupId)
              .updated(edgeCandidate.b, state.nextGroupId)

            val groupToPoints = state.groupToPoints
              .updated(
                state.nextGroupId,
                state.groupToPoints(state.nextGroupId).union(Set(edgeCandidate.a, edgeCandidate.b))
              )

            State(
              pointToGroup = pointToGroupUpdated,
              nextGroupId = state.nextGroupId + 1,
              groupToPoints = groupToPoints,
              numJunctions = state.numJunctions + 1,
              nextEdgeIdx = state.nextEdgeIdx + 1
            )

          case (None, Some(bGroup)) =>
            // join group b
            val pointToGroupUpdated = state.pointToGroup.updated(edgeCandidate.a, bGroup)
            val groupToPoints = state.groupToPoints
              .updated(
                bGroup,
                state.groupToPoints(bGroup).union(Set(edgeCandidate.a))
              )

            State(
              pointToGroup = pointToGroupUpdated,
              nextGroupId = state.nextGroupId,
              groupToPoints = groupToPoints,
              numJunctions = state.numJunctions + 1,
              nextEdgeIdx = state.nextEdgeIdx + 1
            )

          case (Some(aGroup), None) =>
            // join group b
            val pointToGroupUpdated = state.pointToGroup.updated(edgeCandidate.b, aGroup)
            val groupToPoints = state.groupToPoints
              .updated(
                aGroup,
                state.groupToPoints(aGroup).union(Set(edgeCandidate.b))
              )

            State(
              pointToGroup = pointToGroupUpdated,
              nextGroupId = state.nextGroupId,
              groupToPoints = groupToPoints,
              numJunctions = state.numJunctions + 1,
              nextEdgeIdx = state.nextEdgeIdx + 1
            )
          case (Some(aGroup), Some(bGroup)) if aGroup == bGroup => state.copy(numJunctions=state.numJunctions + 1, nextEdgeIdx = state.nextEdgeIdx + 1)
          case (Some(aGroup), Some(bGroup)) =>
            val bGroupPoints = state.groupToPoints(bGroup)

            val pointToGroupUpdated = bGroupPoints.foldLeft(state.pointToGroup) { case (c, p) =>
              c.updated(p, aGroup)
            }

            val groupToPoints = state.groupToPoints
              .updated(
                aGroup,
                state.groupToPoints(aGroup).union(state.groupToPoints(bGroup))
              )
              .removed(bGroup)

            State(
              pointToGroup = pointToGroupUpdated,
              nextGroupId = state.nextGroupId,
              groupToPoints = groupToPoints,
              numJunctions = state.numJunctions + 1,
              nextEdgeIdx = state.nextEdgeIdx + 1
            )
        }
//        println(state)
//        println(newState)
        iterate1000(newState)
      }

    val lastState = iterate1000(initState)

    val groupOfPoints = lastState.groupToPoints.view.values.toList

    val topGroups = groupOfPoints.sortBy(_.size)(Ordering.ordered[Int].reverse).take(3)

    topGroups.map(_.size.toLong).product.toString
  }
}

private object Day8Problem2 extends Day8Base {
  def fromList(l: List[Long]) = Point3D(l(0), l(1), l(2))

  override def run(inputFile: List[String]): String = {
    val points = inputFile.map(v => fromList(v.split(",").map(_.toLong).toList))

    val edges = points.combinations(2).toList.map(l => Edge(l(0), l(1)))

    val sortedEdges = edges.sortBy(e => e.distance).toVector

    case class State(
                      pointToGroup: Map[Point3D, Int],
                      nextGroupId: Int,
                      groupToPoints: Map[Int, Set[Point3D]],
                      numJunctions: Int,
                      nextEdgeIdx: Int
                    ) {
      override def toString: String = {
        val a = pointToGroup.map(_.toString()).toList.mkString("\n")
        val b = groupToPoints.map(_.toString()).toList.mkString("\n")
        s"--pointToGroup\n$a\n--groupToPoints\n$b"
      }
    }

    val initState = State(Map.empty, 0, Map.empty.withDefault(_ => Set.empty), 0, 0)

    @tailrec
    def iterate1000(state: State): State = {
      val edgeCandidate = sortedEdges(state.nextEdgeIdx)
      //        println(s"${edgeCandidate}")

      val aGroup = state.pointToGroup.get(edgeCandidate.a)
      val bGroup = state.pointToGroup.get(edgeCandidate.b)

      val newState = (aGroup, bGroup) match {
        case (None, None) =>
          val pointToGroupUpdated = state.pointToGroup
            .updated(edgeCandidate.a, state.nextGroupId)
            .updated(edgeCandidate.b, state.nextGroupId)

          val groupToPoints = state.groupToPoints
            .updated(
              state.nextGroupId,
              state.groupToPoints(state.nextGroupId).union(Set(edgeCandidate.a, edgeCandidate.b))
            )

          State(
            pointToGroup = pointToGroupUpdated,
            nextGroupId = state.nextGroupId + 1,
            groupToPoints = groupToPoints,
            numJunctions = state.numJunctions + 1,
            nextEdgeIdx = state.nextEdgeIdx + 1
          )

        case (None, Some(bGroup)) =>
          // join group b
          val pointToGroupUpdated = state.pointToGroup.updated(edgeCandidate.a, bGroup)
          val groupToPoints = state.groupToPoints
            .updated(
              bGroup,
              state.groupToPoints(bGroup).union(Set(edgeCandidate.a))
            )

          State(
            pointToGroup = pointToGroupUpdated,
            nextGroupId = state.nextGroupId,
            groupToPoints = groupToPoints,
            numJunctions = state.numJunctions + 1,
            nextEdgeIdx = state.nextEdgeIdx + 1
          )

        case (Some(aGroup), None) =>
          // join group b
          val pointToGroupUpdated = state.pointToGroup.updated(edgeCandidate.b, aGroup)
          val groupToPoints = state.groupToPoints
            .updated(
              aGroup,
              state.groupToPoints(aGroup).union(Set(edgeCandidate.b))
            )

          State(
            pointToGroup = pointToGroupUpdated,
            nextGroupId = state.nextGroupId,
            groupToPoints = groupToPoints,
            numJunctions = state.numJunctions + 1,
            nextEdgeIdx = state.nextEdgeIdx + 1
          )
        case (Some(aGroup), Some(bGroup)) if aGroup == bGroup => state.copy(numJunctions = state.numJunctions + 1, nextEdgeIdx = state.nextEdgeIdx + 1)
        case (Some(aGroup), Some(bGroup)) =>
          val bGroupPoints = state.groupToPoints(bGroup)

          val pointToGroupUpdated = bGroupPoints.foldLeft(state.pointToGroup) { case (c, p) =>
            c.updated(p, aGroup)
          }

          val groupToPoints = state.groupToPoints
            .updated(
              aGroup,
              state.groupToPoints(aGroup).union(state.groupToPoints(bGroup))
            )
            .removed(bGroup)

          State(
            pointToGroup = pointToGroupUpdated,
            nextGroupId = state.nextGroupId,
            groupToPoints = groupToPoints,
            numJunctions = state.numJunctions + 1,
            nextEdgeIdx = state.nextEdgeIdx + 1
          )
      }

      if (newState.groupToPoints.size == 1 && newState.pointToGroup.keySet.size == 1000) {
        println(edgeCandidate)
        println("Answer")
        println(BigInt(edgeCandidate.a.x) * BigInt(edgeCandidate.b.x))
        newState
      } else {
        iterate1000(newState)
      }
    }

    val lastState = iterate1000(initState)

    val groupOfPoints = lastState.groupToPoints.view.values.toList

    val topGroups = groupOfPoints.sortBy(_.size)(Ordering.ordered[Int].reverse).take(3)

    topGroups.map(_.size.toLong).product.toString
  }
}
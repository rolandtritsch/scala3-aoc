package aoc2023.day25

/** Residual-flow representation of the undirected wiring diagram.
  *
  * Each undirected wire `k` becomes directed arcs `2k` and `2k + 1`; the two arcs are each other's
  * reverse (`arc ^ 1`), and both start with residual capacity one.
  */
final case class FlowGraph(adjacency: Vector[Vector[Int]], toNode: Vector[Int])

/** Build the residual-flow graph from a validated wiring diagram. */
def buildFlowGraph(diagram: WiringDiagram): FlowGraph =
  val indexByName = diagram.components.zipWithIndex.toMap
  val initial = FlowGraph(Vector.fill(diagram.components.length)(Vector.empty), Vector.empty)
  diagram.connections.zipWithIndex.foldLeft(initial) { case (graph, (connection, edgeIndex)) =>
    val from = indexByName(connection.first)
    val to = indexByName(connection.second)
    val forwardArc = edgeIndex * 2
    val backwardArc = forwardArc + 1
    FlowGraph(
      graph.adjacency.updated(from, graph.adjacency(from) :+ forwardArc)
        .updated(to, graph.adjacency(to) :+ backwardArc),
      graph.toNode :+ to :+ from,
    )
  }
end buildFlowGraph

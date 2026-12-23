package aoc2026.day06

/** The wiring described by the manual: the undirected wires between lights. */
final case class Wiring(connections: Seq[Connection])

/** Each light's wired neighbours.
  *
  * A wire is undirected, so each connection joins both of its lights; repeated connections collapse
  * into the same neighbour.
  */
def adjacency(wiring: Wiring): Map[LightId, Set[LightId]] = wiring.connections
  .foldLeft(Map.empty[LightId, Set[LightId]]) { (graph, connection) =>
    connect(graph, connection.first, connection.second)
  }

/** The graph with one undirected wire added between the two lights. */
private def connect(
    graph: Map[LightId, Set[LightId]],
    first: LightId,
    second: LightId,
): Map[LightId, Set[LightId]] = graph.updated(first, graph.getOrElse(first, Set.empty) + second)
  .updated(second, graph.getOrElse(second, Set.empty) + first)
end connect

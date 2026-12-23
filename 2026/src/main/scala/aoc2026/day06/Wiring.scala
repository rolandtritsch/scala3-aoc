package aoc2026.day06

import scala.annotation.tailrec
import scala.collection.immutable.Queue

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

/** Shortest wire distances from `start` to every light reachable from it.
  *
  * Breadth-first, so the first time a light is seen is at its shortest distance; the start light is
  * always present, so the result is never empty. Both parts measure wires from corner lights.
  */
def distances(graph: Map[LightId, Set[LightId]], start: LightId): Map[LightId, Int] =
  @tailrec
  def loop(queue: Queue[(LightId, Int)], seen: Map[LightId, Int]): Map[LightId, Int] =
    queue.dequeueOption match
      case None                            => seen
      case Some(((light, distance), rest)) =>
        val discovered = graph.getOrElse(light, Set.empty).filterNot(seen.contains)
          .map(neighbour => (neighbour, distance + 1))
        loop(rest.enqueueAll(discovered), seen ++ discovered)
  end loop
  loop(Queue(start -> 0), Map(start -> 0))
end distances

package aoc2022.day16

import scala.annotation.tailrec
import scala.collection.immutable.Queue

/** Shortest tunnel distance from `from` to every reachable valve. */
private[day16] def shortestDistances(input: Input, from: ValveName): Map[ValveName, Int] =
  val graph = adjacency(input)
  @tailrec
  def loop(queue: Queue[(ValveName, Int)], distances: Map[ValveName, Int]): Map[ValveName, Int] =
    queue.dequeueOption match
      case None                              => distances
      case Some(((current, distance), rest)) =>
        val next = graph.getOrElse(current, Set.empty).filterNot(distances.contains)
        val added = next.map(name => name -> (distance + 1))
        loop(rest.enqueueAll(added), distances ++ added)
  end loop
  loop(Queue(from -> 0), Map(from -> 0))
end shortestDistances

/** Undirected adjacency of every valve, built from the described tunnels. */
private def adjacency(input: Input): Map[ValveName, Set[ValveName]] =
  def connect(
      edges: Map[ValveName, Set[ValveName]],
      a: ValveName,
      b: ValveName,
  ): Map[ValveName, Set[ValveName]] = edges.updated(a, edges.getOrElse(a, Set.empty) + b)
  input.valves.values.foldLeft(Map.empty[ValveName, Set[ValveName]]) { (graph, valve) =>
    valve.tunnels.foldLeft(graph) { (edges, target) =>
      connect(connect(edges, valve.name, target), target, valve.name)
    }
  }
end adjacency

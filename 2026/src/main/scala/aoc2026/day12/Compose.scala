package aoc2026.day12

import scala.annotation.tailrec
import scala.collection.immutable.Queue
import scala.collection.immutable.TreeMap

import aoc2026.util.AocError

/** Expand one room's recursive template into a region built from the previous level's summaries. */
def compose(
    room: Room,
    childRegions: Map[Char, Region],
    childSize: Long,
): Either[AocError, Region] = resolveChildren(room, childRegions).map { children =>
  val grid = children.zipWithIndex
    .flatMap((row, y) => row.zipWithIndex.map((region, x) => (x, y) -> region)).toMap
  val n = children.size
  val nodes = grid.toVector.flatMap { case ((x, y), region) =>
    region.terminals.map(port => Node(x, y, port))
  }.toSet
  val adjacency = buildAdjacency(grid, n)
  val parentPorts = mapParentPorts(grid, n, childSize)
  val componentIds = connectedComponents(nodes, adjacency)
  val grouped = parentPorts.toVector.groupBy { case (node, _) => componentIds.getOrElse(node, -1) }
  val terminalDistances = grouped.values.filter(_.size >= 2)
    .foldLeft(Map.empty[Port, Map[Port, Long]]) { case (acc, entries) =>
      entries.foldLeft(acc) { case (withSource, (sourceNode, sourcePort)) =>
        val reachable = dijkstra(sourceNode, adjacency)
        entries.foldLeft(withSource) { case (current, (targetNode, targetPort)) =>
          if targetNode == sourceNode then current
          else
            reachable.get(targetNode) match
              case Some(distance) => current.updated(
                  sourcePort,
                  current.getOrElse(sourcePort, Map.empty[Port, Long]).updated(targetPort, distance),
                )
              case None => current
        }
      }
    }
  val terminals = terminalDistances.keys.toSeq.sortBy(port => (port.side.ordinal, port.index))
  Region(childSize * n.toLong, terminals, terminalDistances)
}
end compose

/** Resolve every room name in the recursive template to its previous-level region summary. */
private def resolveChildren(
    room: Room,
    childRegions: Map[Char, Region],
): Either[AocError, Vector[Vector[Region]]] = room.recursive
  .foldLeft[Either[AocError, Vector[Vector[Region]]]](Right(Vector.empty)) { (acc, row) =>
    acc.flatMap { rows =>
      row.foldLeft[Either[AocError, Vector[Region]]](Right(Vector.empty)) { (innerAcc, name) =>
        innerAcc.flatMap { regions =>
          childRegions.get(name).toRight(AocError.ValidationError(s"room '${room
              .name}' recursive diagram references unknown room '$name'"))
            .map(child => regions :+ child)
        }
      }.map(regions => rows :+ regions)
    }
  }
end resolveChildren

/** Build the port graph inside one parent region: child-internal paths plus steps across seams. */
private def buildAdjacency(grid: Map[(Int, Int), Region], n: Int): Map[Node, Vector[(Node, Long)]] =
  val internal = grid.toVector
    .foldLeft(Map.empty[Node, Vector[(Node, Long)]]) { case (adjacency, ((x, y), region)) =>
      region.distances.foldLeft(adjacency) { case (byFrom, (fromPort, toMap)) =>
        toMap.foldLeft(byFrom) { case (current, (toPort, weight)) =>
          addEdge(current, Node(x, y, fromPort), Node(x, y, toPort), weight)
        }
      }
    }
  grid.toVector.foldLeft(internal) { case (adjacency, ((x, y), region)) =>
    val withRight =
      if x + 1 < n then
        grid.get((x + 1, y)) match
          case Some(east) =>
            connectInterface(adjacency, x, y, region, x + 1, y, east, Side.Right, Side.Left)
          case None => adjacency
      else adjacency
    if y + 1 < n then
      grid.get((x, y + 1)) match
        case Some(south) =>
          connectInterface(withRight, x, y, region, x, y + 1, south, Side.Down, Side.Up)
        case None => withRight
    else withRight
  }
end buildAdjacency

/** Add weight-1 edges between matching doorways across a shared wall of two child regions. */
private def connectInterface(
    adjacency: Map[Node, Vector[(Node, Long)]],
    fromX: Int,
    fromY: Int,
    from: Region,
    toX: Int,
    toY: Int,
    to: Region,
    fromSide: Side,
    toSide: Side,
): Map[Node, Vector[(Node, Long)]] =
  val toTerminals = to.terminals.toSet
  from.terminals.filter(_.side == fromSide).foldLeft(adjacency) { (acc, port) =>
    val matching = Port(toSide, port.index)
    if toTerminals.contains(matching) then
      val source = Node(fromX, fromY, port)
      val target = Node(toX, toY, matching)
      addEdge(addEdge(acc, source, target, 1L), target, source, 1L)
    else acc
  }
end connectInterface

/** Add one directed weighted edge to the adjacency map. */
private def addEdge(
    adjacency: Map[Node, Vector[(Node, Long)]],
    from: Node,
    to: Node,
    weight: Long,
): Map[Node, Vector[(Node, Long)]] = adjacency
  .updated(from, adjacency.getOrElse(from, Vector.empty) :+ (to -> weight))
end addEdge

/** Map each outer boundary node of a child onto its port index in the parent region. */
private def mapParentPorts(grid: Map[(Int, Int), Region], n: Int, childSize: Long)
    : Map[Node, Port] = grid.toVector.foldLeft(Map.empty[Node, Port]) {
  case (acc, ((x, y), region)) => region.terminals.foldLeft(acc) { (current, port) =>
      val mapped =
        if port.side == Side.Left && x == 0 then
          Some(Port(Side.Left, y.toLong * childSize + port.index))
        else if port.side == Side.Right && x == n - 1 then
          Some(Port(Side.Right, y.toLong * childSize + port.index))
        else if port.side == Side.Up && y == 0 then
          Some(Port(Side.Up, x.toLong * childSize + port.index))
        else
          Option.when(port.side == Side.Down && y == n - 1)(Port(
            Side.Down,
            x.toLong * childSize + port.index,
          ))
      mapped match
        case Some(parentPort) => current.updated(Node(x, y, port), parentPort)
        case None             => current
    }
}
end mapParentPorts

/** Assign one component id per connected component of the port graph. */
private def connectedComponents(
    nodes: Set[Node],
    adjacency: Map[Node, Vector[(Node, Long)]],
): Map[Node, Int] =
  val initial: (Int, Map[Node, Int]) = (0, Map.empty[Node, Int])
  val (_, assigned) = nodes.toSeq
    .sortBy(node => (node.x, node.y, node.port.side.ordinal, node.port.index))
    .foldLeft(initial) { case ((nextId, ids), start) =>
      if ids.contains(start) then (nextId, ids)
      else
        val reached = reachableFrom(start, adjacency)
        val updated = reached.foldLeft(ids)((acc, node) => acc.updated(node, nextId))
        (nextId + 1, updated)
    }
  assigned
end connectedComponents

/** All nodes reachable from `start` through graph edges, ignoring weights. */
private def reachableFrom(start: Node, adjacency: Map[Node, Vector[(Node, Long)]]): Set[Node] =
  @tailrec
  def loop(queue: Queue[Node], seen: Set[Node]): Set[Node] = queue.dequeueOption match
    case None               => seen
    case Some((node, rest)) =>
      val neighbors = adjacency.getOrElse(node, Vector.empty).map { case (neighbor, _) => neighbor }
      val (nextQueue, nextSeen) = neighbors
        .foldLeft((rest, seen)) { case ((accQueue, accSeen), neighbor) =>
          if accSeen.contains(neighbor) then (accQueue, accSeen)
          else (accQueue.enqueue(neighbor), accSeen + neighbor)
        }
      loop(nextQueue, nextSeen)
  end loop

  loop(Queue(start), Set(start))
end reachableFrom

/** Shortest weighted distances from `start` to every reachable node. */
private def dijkstra(start: Node, adjacency: Map[Node, Vector[(Node, Long)]]): Map[Node, Long] =
  @tailrec
  def loop(
      visited: Set[Node],
      distances: Map[Node, Long],
      queue: TreeMap[Long, Set[Node]],
  ): Map[Node, Long] = queue.headOption match
    case None                      => distances
    case Some((distance, pending)) => pending.headOption match
        case None       => loop(visited, distances, queue - distance)
        case Some(node) =>
          val remaining = pending - node
          val restQueue =
            if remaining.isEmpty then queue - distance else queue.updated(distance, remaining)
          if visited.contains(node) || !distances.get(node).contains(distance) then
            loop(visited, distances, restQueue)
          else
            val (nextDistances, nextQueue) = adjacency.getOrElse(node, Vector.empty)
              .foldLeft((distances, restQueue)) {
                case ((accDistances, accQueue), (neighbor, weight)) =>
                  if visited.contains(neighbor) then (accDistances, accQueue)
                  else
                    val candidate = distance + weight
                    if accDistances.get(neighbor).exists(_ <= candidate) then
                      (accDistances, accQueue)
                    else
                      val updatedQueue = accQueue.updatedWith(candidate) {
                        case Some(nodes) => Some(nodes + neighbor)
                        case None        => Some(Set(neighbor))
                      }
                      (accDistances.updated(neighbor, candidate), updatedQueue)
              }
            loop(visited + node, nextDistances, nextQueue)
  end loop

  loop(Set.empty, Map(start -> 0L), TreeMap(0L -> Set(start)))
end dijkstra

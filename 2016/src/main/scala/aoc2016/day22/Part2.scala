package aoc2016.day22

import scala.annotation.tailrec
import scala.collection.immutable.Queue

/** The part-two answer: the fewest steps to move the goal data from the top-right node to (0, 0).
  *
  * The cluster is a grid of interchangeable "normal" nodes plus a barrier of "wall" nodes that are
  * too full for the empty node to enter. The empty node is the only free space, so it first travels
  * to the cell immediately left of the goal, then shuttles the goal left one cell at a time. After
  * the first slide each further slide costs five steps: four to walk the empty node around the goal
  * (the direct two-step path is blocked by the goal itself) and one to slide the goal into the
  * vacated cell. Returns `None` when there is no empty node, no goal, or no route to the goal's
  * neighbour.
  */
def part2(input: Input): Option[Int] =
  for
    hole <- input.nodes.find(_.isEmpty)
    goal <- input.nodes.filter(_.y == 0).maxByOption(_.x)
    answer <-
      if goal.x == 0 then Some(0)
      else
        shortestPath(input.nodes, hole.size, (hole.x, hole.y), (goal.x - 1, 0))
          .map(distance => distance + 1 + (goal.x - 1) * 5)
  yield answer
end part2

/** Breadth-first search for the fewest steps the empty node needs to reach `target`.
  *
  * A node is a wall when its used space exceeds the empty node's capacity: the empty node can only
  * absorb a neighbour whose used space fits inside its own size. Every normal node is small enough
  * while the barrier nodes are not, so the empty node must route around them. The FIFO queue visits
  * cells in shortest-path order, so the first time the target is dequeued its distance is minimal.
  */
private def shortestPath(
    nodes: Seq[Node],
    emptySize: Long,
    start: (Int, Int),
    target: (Int, Int),
): Option[Int] =
  val byPosition = nodes.map(node => (node.x, node.y) -> node).toMap
  search(Queue((start, 0)), Set(start), byPosition, emptySize, target)
end shortestPath

@tailrec
private def search(
    queue: Queue[((Int, Int), Int)],
    visited: Set[(Int, Int)],
    byPosition: Map[(Int, Int), Node],
    emptySize: Long,
    target: (Int, Int),
): Option[Int] = queue.dequeueOption match
  case None                                 => None
  case Some(((position, steps), remaining)) =>
    if position == target then Some(steps)
    else
      val next = neighbours(position).filter(byPosition.contains).filterNot(visited)
        .filter(candidate => byPosition.get(candidate).exists(_.used <= emptySize))
      search(
        remaining.enqueueAll(next.map(_ -> (steps + 1))),
        visited ++ next,
        byPosition,
        emptySize,
        target,
      )
end search

/** The four orthogonal neighbours of a grid position. */
private def neighbours(position: (Int, Int)): Seq[(Int, Int)] = Seq(
  (position._1 - 1, position._2),
  (position._1 + 1, position._2),
  (position._1, position._2 - 1),
  (position._1, position._2 + 1),
)
end neighbours

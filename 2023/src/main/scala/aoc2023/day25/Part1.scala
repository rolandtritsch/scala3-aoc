package aoc2023.day25

import scala.annotation.tailrec

/** Product of the two group sizes for a three-wire cut, if one exists. */
def part1(diagram: WiringDiagram): Option[Long] =
  val graph = buildFlowGraph(diagram)
  val nodeCount = diagram.components.length
  if nodeCount < 2 then None else minCutProduct(graph, nodeCount)

/** Try each sink against component 0 until an s-t max flow of exactly three wires appears. */
private def minCutProduct(graph: FlowGraph, nodeCount: Int): Option[Long] =
  @tailrec
  def attempt(sink: Int): Option[Long] =
    if sink >= nodeCount then None
    else
      val residual = Array.fill(graph.toNode.length)(1)
      val flow = maxFlowCapped(0, sink, graph, residual, limit = 4)
      if flow == 3 then
        val side = reachableCount(0, graph, residual)
        Some(side.toLong * (nodeCount - side).toLong)
      else attempt(sink + 1)
  end attempt
  attempt(1)
end minCutProduct

/** Augment unit-capacity augmenting paths until no path remains or `limit` units of flow are sent.
  */
private def maxFlowCapped(
    source: Int,
    sink: Int,
    graph: FlowGraph,
    residual: Array[Int],
    limit: Int,
): Int =
  @tailrec
  def loop(flow: Int): Int =
    if flow >= limit then flow
    else
      val parent = Array.fill(graph.toNode.length)(-1)
      if findAugmentingArcs(source, sink, graph, residual, parent) then
        augmentPath(source, sink, graph, parent, residual)
        loop(flow + 1)
      else flow
  end loop
  loop(0)
end maxFlowCapped

/** Depth-first search in the residual graph, recording the parent arc of each reached node. */
private def findAugmentingArcs(
    source: Int,
    sink: Int,
    graph: FlowGraph,
    residual: Array[Int],
    parent: Array[Int],
): Boolean =
  parent(source) = -2
  @tailrec
  def search(stack: List[Int]): Boolean = stack match
    case Nil          => false
    case node :: rest =>
      if node == sink then true
      else
        val (pushed, pending) = graph.adjacency(node)
          .foldLeft((List.empty[Int], rest)) { case ((newlyFound, remaining), arc) =>
            val next = graph.toNode(arc)
            if residual(arc) > 0 && parent(next) == -1 then
              parent(next) = arc
              (next :: newlyFound, remaining)
            else (newlyFound, remaining)
          }
        search(pushed ::: pending)
  end search
  search(List(source))
end findAugmentingArcs

/** Walk the recorded parent arcs back from the sink and flip one unit of residual capacity. */
private def augmentPath(
    source: Int,
    sink: Int,
    graph: FlowGraph,
    parent: Array[Int],
    residual: Array[Int],
): Unit =
  @tailrec
  def loop(node: Int): Unit =
    if node == source then ()
    else
      val arc = parent(node)
      residual(arc) -= 1
      residual(arc ^ 1) += 1
      loop(graph.toNode(arc ^ 1))
  end loop
  loop(sink)
end augmentPath

/** Count nodes reachable from the source in the final residual graph (one side of the cut). */
private def reachableCount(source: Int, graph: FlowGraph, residual: Array[Int]): Int =
  val visited = Array.fill(graph.toNode.length)(false)
  visited(source) = true
  @tailrec
  def search(stack: List[Int], count: Int): Int = stack match
    case Nil          => count
    case node :: rest =>
      val (pushed, pending, nextCount) = graph.adjacency(node)
        .foldLeft((List.empty[Int], rest, count)) { case ((newlyFound, remaining, total), arc) =>
          val next = graph.toNode(arc)
          if residual(arc) > 0 && !visited(next) then
            visited(next) = true
            (next :: newlyFound, remaining, total + 1)
          else (newlyFound, remaining, total)
        }
      search(pushed ::: pending, nextCount)
  end search
  search(List(source), 1)
end reachableCount

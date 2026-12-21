package aoc2023.day08

/** The cyclic navigation instructions and the complete route table. */
final case class Wasteland(instructions: Seq[Direction], routes: Map[Node, Route])

/** Follow one direction from a node, or None when the node has no route. */
def step(wasteland: Wasteland, node: Node, direction: Direction): Option[Node] = wasteland.routes
  .get(node).map(route => nextNode(route, direction))

package aoc2023.day08

/** The left and right destinations of one node. */
final case class Route(left: Node, right: Node)

/** The destination reached by following one direction from this route. */
def nextNode(route: Route, direction: Direction): Node = direction match
  case Direction.Left  => route.left
  case Direction.Right => route.right

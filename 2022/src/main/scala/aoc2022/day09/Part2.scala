package aoc2022.day09

/** Simulate a ten-knot rope and count the distinct positions visited by the tail. */
def part2(input: Input): Int =
  val moves = input.motions.flatMap(motion => Seq.fill(motion.steps)(motion.direction))
  val origin = Position(0, 0)
  // Every knot starts overlapping at the origin.
  val rope = Seq.fill(10)(origin)
  val states = moves.scanLeft(rope)(followRope)
  states.distinctBy(_.last).size
end part2

/** Advance a knot chain by one head step; each knot follows the one ahead of it. */
private def followRope(knots: Seq[Position], direction: Direction): Seq[Position] = knots match
  case head +: tail =>
    val nextHead = stepPosition(head, direction)
    tail.scanLeft(nextHead)(follow)
  case _ => knots

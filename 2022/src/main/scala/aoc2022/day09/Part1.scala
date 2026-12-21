package aoc2022.day09

/** Simulate a two-knot rope and count the distinct positions visited by the tail. */
def part1(input: Input): Int =
  val moves = input.motions.flatMap(motion => Seq.fill(motion.steps)(motion.direction))
  val origin = Position(0, 0)
  val states = moves.scanLeft((origin, origin)) { case ((head, tail), direction) =>
    val nextHead = stepPosition(head, direction)
    (nextHead, follow(nextHead, tail))
  }
  states.distinctBy(_._2).size
end part1

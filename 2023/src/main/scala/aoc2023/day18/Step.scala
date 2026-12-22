package aoc2023.day18

/** One dig instruction: explicit heading and distance, edge colour, and the colour's encoded dig.
  */
final case class Step(direction: Direction, distance: Long, color: Color, encoded: Dig)

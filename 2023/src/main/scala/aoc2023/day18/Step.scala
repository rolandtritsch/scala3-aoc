package aoc2023.day18

/** One dig instruction: a heading, a distance in metres, and the trench's edge colour. */
final case class Step(direction: Direction, distance: Long, color: Color)

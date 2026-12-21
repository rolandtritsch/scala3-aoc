package aoc2021.day02

/** Apply one command to the submarine position. */
private def move(position: Position, command: Command): Position = command match
  case Command.Forward(distance) => Position(position.horizontal + distance, position.depth)
  case Command.Down(distance)    => Position(position.horizontal, position.depth + distance)
  case Command.Up(distance)      => Position(position.horizontal, position.depth - distance)

/** Multiply the final horizontal position by the final depth. */
def part1(input: Input): Int =
  val position = input.course.foldLeft(Position(0, 0))(move)
  position.horizontal * position.depth

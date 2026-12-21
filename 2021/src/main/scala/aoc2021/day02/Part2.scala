package aoc2021.day02

/** Submarine state under the part 2 rules: horizontal position, depth, and aim. */
private final case class AimedState(horizontal: Int, depth: Int, aim: Int)
end AimedState

/** Apply one command to the aimed state; only forward movement changes depth, by aim. */
private def dive(state: AimedState, command: Command): AimedState = command match
  case Command.Forward(distance) =>
    AimedState(state.horizontal + distance, state.depth + state.aim * distance, state.aim)
  case Command.Down(distance) => AimedState(state.horizontal, state.depth, state.aim + distance)
  case Command.Up(distance)   => AimedState(state.horizontal, state.depth, state.aim - distance)

/** Multiply the final horizontal position by the final depth under the aimed rules. */
def part2(input: Input): Long =
  val state = input.course.foldLeft(AimedState(0, 0, 0))(dive)
  state.horizontal.toLong * state.depth.toLong

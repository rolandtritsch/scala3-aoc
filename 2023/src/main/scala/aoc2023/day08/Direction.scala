package aoc2023.day08

/** One left/right step from the navigation instructions. */
enum Direction:
  case Left, Right
end Direction

/** Translate an instruction character into its direction, rejecting anything else. */
private[day08] def parseDirection(char: Char): Option[Direction] =
  if char == 'L' then Some(Direction.Left) else Option.when(char == 'R')(Direction.Right)

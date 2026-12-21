package aoc2022.day22

import scala.annotation.tailrec

/** Final password after following the path on the flat, wrap-around board. */
def part1(input: Input): Int =
  val (position, facing) = follow(input.board, input.path)
  1000 * (position.row + 1) + 4 * (position.column + 1) + facing.index

private def follow(board: Board, path: Seq[Instruction]): (Position, Facing) = path
  .foldLeft((board.start, Facing.Right)) { (state, instruction) =>
    val (position, facing) = state
    instruction match
      case Instruction.Move(steps)     => (advance(board, position, facing, steps), facing)
      case Instruction.Turn(direction) => (position, turnFacing(facing, direction))
  }
end follow

private def turnFacing(facing: Facing, direction: TurnDirection): Facing = direction match
  case TurnDirection.Left  => turnLeft(facing)
  case TurnDirection.Right => turnRight(facing)

@tailrec
private def advance(board: Board, position: Position, facing: Facing, steps: Int): Position =
  if steps <= 0 then position
  else
    val next = step(board, position, facing)
    if next == position then position else advance(board, next, facing, steps - 1)

private def step(board: Board, position: Position, facing: Facing): Position =
  val ahead = Position(position.row + facing.rowDelta, position.column + facing.columnDelta)
  val target =
    if board.tiles.contains(ahead) then ahead
    else edgePosition(board, position, facing.rowDelta, facing.columnDelta)
  if board.tiles.get(target).contains(Tile.Open) then target else position
end step

/** The furthest tile behind `current` in the direction opposite its facing (wraparound edge). */
@tailrec
private def edgePosition(board: Board, current: Position, rowStep: Int, columnStep: Int): Position =
  val behind = Position(current.row - rowStep, current.column - columnStep)
  if board.tiles.contains(behind) then edgePosition(board, behind, rowStep, columnStep) else current

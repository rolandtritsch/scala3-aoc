package aoc2022.day22

/** A facing on the board with its password index and one-tile forward step. */
enum Facing(val index: Int, val rowDelta: Int, val columnDelta: Int):
  case Right extends Facing(0, 0, 1)
  case Down extends Facing(1, 1, 0)
  case Left extends Facing(2, 0, -1)
  case Up extends Facing(3, -1, 0)
end Facing

/** Rotate a facing 90 degrees clockwise. */
def turnRight(facing: Facing): Facing = facing match
  case Facing.Right => Facing.Down
  case Facing.Down  => Facing.Left
  case Facing.Left  => Facing.Up
  case Facing.Up    => Facing.Right

/** Rotate a facing 90 degrees counterclockwise. */
def turnLeft(facing: Facing): Facing = facing match
  case Facing.Right => Facing.Up
  case Facing.Up    => Facing.Left
  case Facing.Left  => Facing.Down
  case Facing.Down  => Facing.Right

/** Rotate a facing in place according to a path turn. */
def turnFacing(facing: Facing, direction: TurnDirection): Facing = direction match
  case TurnDirection.Left  => turnLeft(facing)
  case TurnDirection.Right => turnRight(facing)

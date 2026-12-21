package aoc2022.day09

/** A grid position with x increasing right and y increasing up. */
final case class Position(x: Int, y: Int)
end Position

/** Move a position one grid step in the given direction. */
def stepPosition(position: Position, direction: Direction): Position = direction match
  case Direction.Up    => Position(position.x, position.y + 1)
  case Direction.Down  => Position(position.x, position.y - 1)
  case Direction.Left  => Position(position.x - 1, position.y)
  case Direction.Right => Position(position.x + 1, position.y)

/** Where the tail lands after the head reaches `head` from `tail`.
  *
  * Touching (including overlapping) leaves the tail in place; otherwise the tail moves one step
  * toward the head along each axis whose distance exceeds one.
  */
def follow(head: Position, tail: Position): Position =
  val dx = head.x - tail.x
  val dy = head.y - tail.y
  if dx.abs <= 1 && dy.abs <= 1 then tail else Position(tail.x + dx.sign, tail.y + dy.sign)

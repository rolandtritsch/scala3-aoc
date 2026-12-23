package aoc2026.day09

/** A printable trace shape. Every trace connects in exactly two directions. */
enum TraceShape:
  case Vertical, Horizontal, CornerDownRight, CornerDownLeft, CornerUpRight, CornerUpLeft
end TraceShape

/** The two directions a trace shape connects in. */
def connections(shape: TraceShape): (Direction, Direction) = shape match
  case TraceShape.Vertical        => (Direction.Up, Direction.Down)
  case TraceShape.Horizontal      => (Direction.Left, Direction.Right)
  case TraceShape.CornerDownRight => (Direction.Down, Direction.Right)
  case TraceShape.CornerDownLeft  => (Direction.Down, Direction.Left)
  case TraceShape.CornerUpRight   => (Direction.Up, Direction.Right)
  case TraceShape.CornerUpLeft    => (Direction.Up, Direction.Left)
end connections

/** Whether the trace shape connects toward the given direction. */
def connects(shape: TraceShape, direction: Direction): Boolean =
  val (first, second) = connections(shape)
  first == direction || second == direction

/** Base printing time of the shape in microseconds, before the position factor. */
def baseTime(shape: TraceShape): Long = shape match
  case TraceShape.Vertical        => 2L
  case TraceShape.Horizontal      => 3L
  case TraceShape.CornerDownRight => 5L
  case TraceShape.CornerDownLeft  => 7L
  case TraceShape.CornerUpRight   => 11L
  case TraceShape.CornerUpLeft    => 13L
end baseTime

/** Every shape a damaged trace could still be. */
val allShapes: Set[TraceShape] = TraceShape.values.toSet

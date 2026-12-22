package aoc2023.day17

/** A crucible on the map, with its heading and the number of consecutive blocks it just travelled.
  *
  * `straightSteps` counts how many blocks in a row were entered heading in `heading`, including the
  * block at `position`, so it always lies between 1 and the rules' `maxStraightSteps`.
  */
final case class Crucible(position: Position, heading: Direction, straightSteps: Int)

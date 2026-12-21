package aoc2021.day18

/** Result of one explode action: the rewritten number plus leftover carries for outside regulars.
  */
private final case class Explosion(
    result: SnailfishNumber,
    leftCarry: Option[Int],
    rightCarry: Option[Int],
)

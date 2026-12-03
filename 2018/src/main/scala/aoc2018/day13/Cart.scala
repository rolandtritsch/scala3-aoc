package aoc2018.day13

/** A cart on the track: where it is, which way it faces, and how many intersections it has crossed
  * (the counter is taken modulo three at each intersection to pick left/straight/right).
  */
final case class Cart(pos: Pos, facing: Direction, intersectionCount: Int)

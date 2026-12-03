package aoc2018.day13

/** A piece of track under a square.
  *
  * Curved pieces turn a cart by 90 degrees; intersections let a cart turn left, go straight, or
  * turn right according to its per-cart intersection counter.
  */
enum Track:
  case Horizontal, Vertical, CurveSlash, CurveBackslash, Intersection
end Track

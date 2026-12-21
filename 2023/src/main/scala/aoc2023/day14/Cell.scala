package aoc2023.day14

/** One position of the reflector dish platform. */
enum Cell:
  /** An empty space the rounded rocks roll through. */
  case Empty

  /** A rounded rock that rolls when the platform is tilted. */
  case Rounded

  /** A cube-shaped rock that stays in place and anchors the platform. */
  case Cube
end Cell

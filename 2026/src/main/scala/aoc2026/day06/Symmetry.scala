package aoc2026.day06

/** One of the eight symmetries of a square grid: a flip, rotation, or both, about its origin. */
private[day06] enum Symmetry:
  case Identity, FlipX, FlipY, HalfTurn, Swap, SwapFlipX, SwapFlipY, SwapHalfTurn

/** The coordinate a symmetry maps `coordinate` to, measured from the grid's origin. */
private[day06] def rotate(symmetry: Symmetry, coordinate: Coordinate): Coordinate =
  val Coordinate(x, y) = coordinate
  symmetry match
    case Symmetry.Identity     => Coordinate(x, y)
    case Symmetry.FlipX        => Coordinate(x, -y)
    case Symmetry.FlipY        => Coordinate(-x, y)
    case Symmetry.HalfTurn     => Coordinate(-x, -y)
    case Symmetry.Swap         => Coordinate(y, x)
    case Symmetry.SwapFlipX    => Coordinate(y, -x)
    case Symmetry.SwapFlipY    => Coordinate(-y, x)
    case Symmetry.SwapHalfTurn => Coordinate(-y, -x)
end rotate

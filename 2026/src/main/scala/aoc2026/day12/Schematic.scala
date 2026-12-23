package aoc2026.day12

/** A parsed workshop schematic: every room type and the side length of its diagrams. */
final case class Schematic(rooms: Map[Char, Room], gridSize: Int)
end Schematic

/** The single doorway cell in the middle of the given outer wall of a mundane room. */
def doorCell(side: Side, gridSize: Int): (Int, Int) =
  val middle = gridSize / 2
  side match
    case Side.Up    => (0, middle)
    case Side.Down  => (gridSize - 1, middle)
    case Side.Left  => (middle, 0)
    case Side.Right => (middle, gridSize - 1)
end doorCell

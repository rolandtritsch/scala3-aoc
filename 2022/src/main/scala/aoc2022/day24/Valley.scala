package aoc2022.day24

/** The validated valley map: its size, interior blizzards, and the only two open border cells.
  *
  * Walls occupy row 0, row `rows - 1`, column 0, and column `columns - 1`; the interior is the
  * rectangle of rows `1 .. interiorRowCount` and columns `1 .. interiorColumnCount`.
  */
final case class Valley(
    rows: Int,
    columns: Int,
    blizzards: Seq[Blizzard],
    entrance: Position,
    exit: Position,
)
end Valley

/** Number of rows inside the wall border. */
private[day24] def interiorRowCount(valley: Valley): Int = valley.rows - 2

/** Number of columns inside the wall border. */
private[day24] def interiorColumnCount(valley: Valley): Int = valley.columns - 2

/** A position the expedition may occupy: an interior cell or one of the two openings. */
private[day24] def isTraversable(valley: Valley, position: Position): Boolean =
  position == valley.entrance || position == valley.exit ||
    (position.row >= 1 && position.row <= interiorRowCount(valley) && position.column >= 1 &&
      position.column <= interiorColumnCount(valley))

package aoc2023.day14

/** A validated platform grid, with the north row first and the west cell leftmost. */
final case class Platform(rows: Seq[Seq[Cell]])

/** Number of rows, from north to south. */
def height(platform: Platform): Int = platform.rows.length

/** The platform with rows and columns exchanged, so every column becomes a row starting north. */
def transposed(platform: Platform): Platform = Platform(platform.rows.transpose)

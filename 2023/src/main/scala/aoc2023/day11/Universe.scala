package aoc2023.day11

/** A parsed cosmic image: the galaxies it contains and the size of the original grid.
  *
  * `rowCount` and `columnCount` describe the unexpanded image, so the empty rows and columns that
  * cosmic expansion stretches can be derived from the galaxies plus those bounds.
  */
final case class Universe(galaxies: Seq[Position], rowCount: Int, columnCount: Int)

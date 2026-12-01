package aoc2017.day21

/** A square grid of pixels, where `true` is an on (`#`) pixel and `false` is off (`.`). */
final case class Grid(rows: Vector[Vector[Boolean]]):

  /** The grid's size: it is always a square with equal width and height. */
  def size: Int = rows.size

  /** How many pixels are currently on. */
  def onCount: Int = rows.foldLeft(0)((count, row) => count + row.count(identity))

  /** The concise `/`-separated row encoding used by the enhancement rules. */
  def pattern: String = rows.map(row => row.map(if _ then '#' else '.').mkString).mkString("/")
end Grid

object Grid:

  /** Rotate a grid a quarter turn clockwise. */
  def rotateClockwise(grid: Grid): Grid =
    val n = grid.size
    Grid(Vector.tabulate(n)(row => Vector.tabulate(n)(col => grid.rows(n - 1 - col)(row))))

  /** Flip a grid horizontally (left to right). */
  def flip(grid: Grid): Grid = Grid(grid.rows.map(_.reverse))

  /** Every rotation and flip of a grid, de-duplicated.
    *
    * Only the input side of a rule is ever transformed; a match may require any of the four
    * rotations, with or without a preceding flip.
    */
  def orientations(grid: Grid): Vector[Grid] =
    val r0 = grid
    val r1 = rotateClockwise(r0)
    val r2 = rotateClockwise(r1)
    val r3 = rotateClockwise(r2)
    Vector(r0, r1, r2, r3, flip(r0), flip(r1), flip(r2), flip(r3))
  end orientations

  /** Parse a `/`-separated pattern string into a grid, rejecting ragged or non-square input. */
  def fromPattern(pattern: String): Option[Grid] =
    val rows = pattern.split('/').toVector
    val validChars = rows.forall(_.forall(c => c == '#' || c == '.'))
    val square = rows.nonEmpty && rows.forall(_.nonEmpty) &&
      rows.forall(_.length == rows.head.length)
    Option.when(validChars && square)(Grid(rows.map(_.map(_ == '#').toVector)))
  end fromPattern

end Grid

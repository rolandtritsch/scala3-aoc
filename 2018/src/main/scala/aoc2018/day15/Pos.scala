package aoc2018.day15

/** A cave square, addressed by zero-based `row` (top-to-bottom) and `col` (left-to-right). */
final case class Pos(row: Int, col: Int)

/** The four cardinal neighbours of a square, listed in reading order (up, left, right, down). */
private[day15] def neighbours(pos: Pos): Seq[Pos] = Seq(
  Pos(pos.row - 1, pos.col),
  Pos(pos.row, pos.col - 1),
  Pos(pos.row, pos.col + 1),
  Pos(pos.row + 1, pos.col),
)
end neighbours

package aoc2026.day03

/** Count every square whose four corners all hold trees, allowing any rotation.
  *
  * Each unordered pair of trees is tried as a candidate diagonal. For an integral midpoint, the
  * pair determines the square's other two corners by rotating the half-diagonal by a quarter turn.
  * Every square has two diagonals, so dividing the matched diagonal count by two counts each square
  * exactly once.
  */
def part2(forest: Forest): Long =
  val trees = treePositions(forest)
  val treeSet = trees.toSet
  val diagonalCount = trees.zipWithIndex.map((first, index) =>
    trees.drop(index + 1).count(second => isSquareDiagonal(first, second, treeSet))
  ).sum
  diagonalCount / 2
end part2

/** Every tree position in the map, in row-major order. */
private def treePositions(forest: Forest): Seq[TreePosition] = forest.rows.zipWithIndex
  .flatMap((row, rowIndex) =>
    row.zipWithIndex.collect { case (true, column) => TreePosition(rowIndex, column) }
  )

/** Whether these two trees are opposite corners of a square whose other two corners are trees. */
private def isSquareDiagonal(
    first: TreePosition,
    second: TreePosition,
    trees: Set[TreePosition],
): Boolean = otherCorners(first, second)
  .exists((cornerA, cornerB) => trees.contains(cornerA) && trees.contains(cornerB))
end isSquareDiagonal

/** The other two corners when these trees form a square diagonal; `None` when the midpoint is not a
  * grid position, so no grid-aligned rotated square can use them as a diagonal.
  */
private def otherCorners(
    first: TreePosition,
    second: TreePosition,
): Option[(TreePosition, TreePosition)] =
  val rowDelta = second.row - first.row
  val columnDelta = second.column - first.column
  if (rowDelta + columnDelta) % 2 != 0 then None
  else
    val rowSum = first.row + second.row
    val columnSum = first.column + second.column
    val cornerA = TreePosition((rowSum - columnDelta) / 2, (columnSum + rowDelta) / 2)
    val cornerB = TreePosition((rowSum + columnDelta) / 2, (columnSum - rowDelta) / 2)
    Some((cornerA, cornerB))
end otherCorners

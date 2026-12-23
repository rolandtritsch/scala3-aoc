package aoc2026.day03

/** Count every grid-aligned square whose four corners all hold trees.
  *
  * A square is identified by its top-left corner and its side length, so measuring how many sides
  * close a square from each top-left corner counts each square exactly once.
  */
def part1(forest: Forest): Long = (0 until heightOf(forest))
  .map(top => (0 until widthOf(forest)).map(left => squaresFrom(forest, top, left)).sum).sum

/** Number of squares whose top-left corner is the given cell. */
private def squaresFrom(forest: Forest, top: Int, left: Int): Long =
  if !hasTree(forest, top, left) then 0L
  else
    val maxSide = math.min(heightOf(forest) - top, widthOf(forest) - left) - 1
    (1 to maxSide).count(side => isSquare(forest, top, left, side)).toLong

/** Whether the four corners of the square at this top-left corner and side are all trees. */
private def isSquare(forest: Forest, top: Int, left: Int, side: Int): Boolean =
  hasTree(forest, top, left + side) && hasTree(forest, top + side, left) &&
    hasTree(forest, top + side, left + side)

package aoc2022.day08

/** A validated rectangular map of tree heights. */
final case class Forest(rows: Int, columns: Int, heights: Map[Position, Height])

/** True when the position lies inside the forest bounds. */
def contains(forest: Forest, position: Position): Boolean = position.row >= 0 &&
  position.row < forest.rows && position.column >= 0 && position.column < forest.columns

/** The height at a position, if the position is inside the forest. */
def heightAt(forest: Forest, position: Position): Option[Height] = forest.heights.get(position)

/** Heights of the trees between `position` and the edge in `direction`, nearest first.
  *
  * Lazy so a caller checking visibility or viewing distance can stop at the first blocker instead
  * of walking the rest of the row or column.
  */
def heightsToward(forest: Forest, position: Position, direction: Direction): LazyList[Height] =
  def loop(current: Position): LazyList[Height] =
    val next = step(current, direction)
    if contains(forest, next) then heightAt(forest, next).fold(LazyList.empty)(_ #:: loop(next))
    else LazyList.empty
  loop(position)
end heightsToward

package aoc2026.day03

/** A map of the forest, one flag per grid cell: `true` where a tree stands, `false` for bare
  * ground.
  */
final case class Forest(rows: Seq[Seq[Boolean]])

/** Number of rows in the forest map. */
def heightOf(forest: Forest): Int = forest.rows.size

/** Number of columns in the forest map; zero for an empty map. */
def widthOf(forest: Forest): Int = forest.rows.headOption.map(_.size).getOrElse(0)

/** Whether a tree stands at the given row and column; positions outside the map hold no tree. */
def hasTree(forest: Forest, row: Int, column: Int): Boolean = forest.rows.lift(row)
  .flatMap(_.lift(column)).contains(true)

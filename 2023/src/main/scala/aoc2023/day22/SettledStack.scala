package aoc2023.day22

/** Settled bricks with an index from (x, y, bottom layer) to the brick that starts there. */
final case class SettledStack(bricks: Seq[Brick], brickAtBottom: Map[(Int, Int, Int), Int])

/** Drop every brick straight down, bottom-up, until it rests on the ground or another brick. */
def settle(bricks: Seq[Brick]): Seq[Brick] =
  val (_, settled) = bricks.sortBy(_.zMin)
    .foldLeft((Map.empty[(Int, Int), Int], Seq.empty[Brick])) { case ((columnTops, acc), brick) =>
      val restingBottom = footprint(brick).map(column => columnTops.getOrElse(column, 0)).maxOption
        .getOrElse(0) + 1
      val settledBrick = drop(brick, brick.zMin - restingBottom)
      val updatedTops = footprint(brick)
        .foldLeft(columnTops)((tops, column) => tops.updated(column, settledBrick.zMax))
      (updatedTops, settledBrick +: acc)
    }
  settled.reverse
end settle

/** Index settled bricks by the column and bottom layer where each one starts. */
def buildStack(bricks: Seq[Brick]): SettledStack =
  val index = bricks.zipWithIndex.flatMap { (brick, brickIndex) =>
    footprint(brick).map { case (x, y) => (x, y, brick.zMin) -> brickIndex }
  }.toMap
  SettledStack(bricks, index)

/** Indices of the bricks directly supporting the brick at the given index. */
def supporters(stack: SettledStack, brickIndex: Int): Set[Int] =
  val brick = stack.bricks(brickIndex)
  footprint(brick).flatMap { case (x, y) => stack.brickAtBottom.get((x, y, brick.zMin - 1)) }.toSet

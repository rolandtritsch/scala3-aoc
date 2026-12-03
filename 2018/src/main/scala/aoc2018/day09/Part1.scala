package aoc2018.day09

/** Winning score for a marble game: the highest player score once every marble is placed. */
def part1(game: Game): Long = highScore(game)

private[day09] def highScore(game: Game): Long =
  val next = Array.ofDim[Int](game.lastMarble + 1)
  val previous = Array.ofDim[Int](game.lastMarble + 1)
  next(0) = 0
  previous(0) = 0
  val scores = Array.ofDim[Long](game.players)

  def counterClockwise(marble: Int, steps: Int): Int =
    if steps == 0 then marble else counterClockwise(previous(marble), steps - 1)

  val _ = (1 to game.lastMarble).foldLeft(0) { (current, marble) =>
    if marble % 23 == 0 then
      val player = (marble - 1) % game.players
      scores(player) += marble.toLong
      val removed = counterClockwise(current, 7)
      scores(player) += removed.toLong
      val before = previous(removed)
      val after = next(removed)
      next(before) = after
      previous(after) = before
      after
    else
      val before = next(current)
      val after = next(before)
      next(marble) = after
      previous(marble) = before
      next(before) = marble
      previous(after) = marble
      marble
  }
  scores.max
end highScore

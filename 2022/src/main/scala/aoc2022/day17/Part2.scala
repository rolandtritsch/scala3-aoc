package aoc2022.day17

import scala.annotation.tailrec

/** Rocks to simulate for part 2: one trillion. */
private val part2RockCount = 1_000_000_000_000L

/** Rows below the tower top that a falling rock could still reach.
  *
  * The widest rock is four columns wide, so every column's open notch is filled or bridged within a
  * bounded number of rows; keeping this many top rows therefore captures the whole reachable state.
  */
private val visibleRows = 50

/** The tower's top rows relative to its height, plus the next shape and jet positions. */
private final case class CycleKey(shapeIndex: Int, jetIndex: Int, top: Vector[Int])
end CycleKey

/** The tower's height after one trillion rocks have stopped falling. */
def part2(input: Input): Long = heightAfterRocks(input.jets, part2RockCount)

/** Simulate `rockCount` rocks, skipping whole cycles once the configuration repeats. */
def heightAfterRocks(jets: Seq[Jet], rockCount: Long): Long =
  simulate(jets, Tower(Vector.empty, 0), 0L, 0L, rockCount, Map.empty)

@tailrec
private def simulate(
    jets: Seq[Jet],
    tower: Tower,
    dropped: Long,
    heightOffset: Long,
    rockCount: Long,
    seen: Map[CycleKey, (Long, Long)],
): Long =
  if dropped >= rockCount then tower.rows.length + heightOffset
  else
    val height = tower.rows.length + heightOffset
    val key = cycleKey(jets.size, tower, dropped)
    seen.get(key) match
      case Some((seenDropped, seenHeight)) =>
        val period = dropped - seenDropped
        val gain = height - seenHeight
        val cycles = (rockCount - dropped) / period
        if cycles > 0 then
          simulate(
            jets,
            tower,
            dropped + cycles * period,
            heightOffset + cycles * gain,
            rockCount,
            Map.empty,
          )
        else
          simulate(
            jets,
            dropNextRock(jets, tower, dropped),
            dropped + 1,
            heightOffset,
            rockCount,
            seen,
          )
      case None => simulate(
          jets,
          dropNextRock(jets, tower, dropped),
          dropped + 1,
          heightOffset,
          rockCount,
          seen.updated(key, (dropped, height)),
        )
end simulate

/** The repeating indices plus the tower's top rows, translated to be relative to its height. */
private def cycleKey(jetCount: Int, tower: Tower, dropped: Long): CycleKey = CycleKey(
  (dropped % rockCycle.size).toInt,
  (tower.nextJet % jetCount).toInt,
  tower.rows.takeRight(visibleRows),
)

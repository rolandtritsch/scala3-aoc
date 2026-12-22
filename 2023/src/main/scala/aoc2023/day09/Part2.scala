package aoc2023.day09

/** Sum of each history's extrapolated previous value. */
def part2(histories: Seq[History]): Long = histories.map(extrapolateBackwards).sum

/** Extrapolate the value before the first reading of one history. */
def extrapolateBackwards(history: History): Long = differenceRows(Seq.empty, history.values)
  .foldRight(0L)((row, below) => row.headOption.getOrElse(0L) - below)

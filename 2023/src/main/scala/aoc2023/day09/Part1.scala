package aoc2023.day09

/** Sum of each history's extrapolated next value. */
def part1(histories: Seq[History]): Long = histories.map(extrapolate).sum

/** Extrapolate the next value of one history using its finite-difference rows. */
def extrapolate(history: History): Long = differenceRows(Seq.empty, history.values)
  .foldRight(0L)((row, below) => row.lastOption.getOrElse(0L) + below)

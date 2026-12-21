package aoc2023.day09

import scala.annotation.tailrec

/** Sum of each history's extrapolated next value. */
def part1(histories: Seq[History]): Long = histories.map(extrapolate).sum

/** Extrapolate the next value of one history using its finite-difference rows. */
def extrapolate(history: History): Long = differenceRows(Seq.empty, history.values)
  .foldRight(0L)((row, below) => row.lastOption.getOrElse(0L) + below)

/** Expand a history into successive difference rows until one is all zero or single-valued. */
@tailrec
private def differenceRows(acc: Seq[Seq[Long]], current: Seq[Long]): Seq[Seq[Long]] =
  if current.length <= 1 || current.forall(_ == 0L) then (current +: acc).reverse
  else differenceRows(current +: acc, differences(current))

/** Pairwise differences between adjacent values of a row. */
private def differences(values: Seq[Long]): Seq[Long] = values.zip(values.drop(1))
  .map((previous, next) => next - previous)

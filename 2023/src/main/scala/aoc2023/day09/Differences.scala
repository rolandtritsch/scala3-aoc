package aoc2023.day09

import scala.annotation.tailrec

/** Expand a history into successive difference rows until one is all zero or single-valued. */
@tailrec
def differenceRows(acc: Seq[Seq[Long]], current: Seq[Long]): Seq[Seq[Long]] =
  if current.length <= 1 || current.forall(_ == 0L) then (current +: acc).reverse
  else differenceRows(current +: acc, differences(current))

/** Pairwise differences between adjacent values of a row. */
def differences(values: Seq[Long]): Seq[Long] = values.zip(values.drop(1))
  .map((previous, next) => next - previous)

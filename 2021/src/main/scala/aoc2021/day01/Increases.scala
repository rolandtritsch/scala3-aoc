package aoc2021.day01

/** Count how many values are strictly larger than the immediately preceding value. */
private[day01] def countIncreases(values: Seq[Int]): Int = values.zip(values.drop(1))
  .count { case (previous, current) => current > previous }

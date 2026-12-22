package aoc2023.day06

/** Ways to win the single race formed by ignoring the bad kerning on the sheet. */
def part2(races: Seq[Race]): Option[Long] = kerningRace(races).map(waysToBeat)

/** Merge every race into one by concatenating the digits of its times and its distances. */
private def kerningRace(races: Seq[Race]): Option[Race] =
  for
    time <- concatenated(races.map(_.time))
    distance <- concatenated(races.map(_.distance))
  yield Race(time, distance)

/** Concatenate the decimal digits of `values`, or None when the result exceeds a Long. */
private def concatenated(values: Seq[Long]): Option[Long] =
  val merged = values.foldLeft(BigInt(0)) { (total, value) =>
    total * BigInt(10).pow(value.toString.length) + BigInt(value)
  }
  Option.when(merged <= BigInt(Long.MaxValue))(merged.toLong)

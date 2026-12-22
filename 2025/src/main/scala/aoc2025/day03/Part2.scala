package aoc2025.day03

import aoc2025.util.AocError

/** Total output joltage across all banks, turning on exactly twelve batteries per bank. */
def part2(banks: Seq[BatteryBank]): Either[AocError, Long] = banks
  .foldLeft[Either[AocError, Long]](Right(0L)) { (acc, bank) =>
    for
      total <- acc
      joltage <- maxOrderedJoltage(bank, 12)
        .toRight(AocError.ValidationError("expected at least twelve batteries in each bank"))
    yield total + joltage
  }
end part2

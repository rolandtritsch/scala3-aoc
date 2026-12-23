package aoc2026.day10

import aoc2026.util.AocError

/** Product of the fewest instructions needed to settle every region's robots. */
def part1(regions: Seq[Region]): Either[AocError, Long] = regions.zipWithIndex
  .foldLeft[Either[AocError, Long]](Right(1L)) { case (acc, (region, index)) =>
    for
      product <- acc
      instructions <- minimumInstructions(region)
        .toRight(AocError.ValidationError(s"region ${index +
            1} has no complete robot-to-shelter assignment"))
    yield product * instructions
  }
end part1

package aoc2026.day10

import aoc2026.util.AocError

/** Product of the fewest broadcast instructions that settle every region's robots. */
def part2(regions: Seq[Region]): Either[AocError, Long] = regions.zipWithIndex
  .foldLeft[Either[AocError, Long]](Right(1L)) { case (acc, (region, index)) =>
    for
      product <- acc
      gadgets <- broadcastGadgets(region, index + 1)
      instructions <- fewestBroadcastInstructions(gadgets)
        .toRight(AocError.ValidationError(s"region ${index +
            1} cannot settle its robots in broadcast mode"))
    yield product * instructions
  }
end part2

package aoc2021.day19

import aoc2021.util.AocError

/** Count unique beacons once every scanner report is aligned to scanner 0. */
def part1(input: Input): Either[AocError, Int] = reconstruct(input.scanners)
  .map(placed => placed.flatMap(_.beacons).toSet.size)

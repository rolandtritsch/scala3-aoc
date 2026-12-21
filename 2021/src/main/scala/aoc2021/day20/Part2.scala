package aoc2021.day20

import aoc2021.util.AocError

/** Apply the image enhancement fifty times and count the lit pixels in the resulting image. */
def part2(input: Input): Either[AocError, Int] =
  litPixelCount(enhance(input.algorithm, input.image, 50))

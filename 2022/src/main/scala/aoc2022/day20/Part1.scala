package aoc2022.day20

/** Mix the encrypted file once and sum the three grove coordinates. */
def part1(input: Input): Long =
  val mixed = mix(input.values)
  val size = mixed.size
  val zeroIndex = mixed.indexWhere(_.value == 0L)
  Seq(1000, 2000, 3000).map(offset => mixed((zeroIndex + offset) % size).value).sum

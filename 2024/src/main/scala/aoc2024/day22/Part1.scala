package aoc2024.day22

/** Sum each buyer's 2000th generated secret number. */
def part1(initialSecrets: Seq[Secret]): Long = initialSecrets
  .map(secret => secretValue(advance(secret, 2000))).sum

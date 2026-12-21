package aoc2022.day20

private val decryptionKey = 811589153L

/** Apply the decryption key, mix ten times, and sum the three grove coordinates. */
def part2(input: Input): Long = groveSum(mixRounds(input.values, decryptionKey, 10))

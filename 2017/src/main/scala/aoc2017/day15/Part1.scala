package aoc2017.day15

private val generatorAModulus: Long = 2147483647L
private val generatorAFactor: Long = 16807L
private val generatorBFactor: Long = 48271L
private val lowestBitsMask: Long = 0xffffL

/** Count how many of the first 40,000,000 generator pairs match in their lowest 16 bits. */
def part1(input: Input): Int = countMatches(input, 40000000)

private def countMatches(input: Input, pairs: Int): Int =
  @scala.annotation.tailrec
  def loop(a: Long, b: Long, remaining: Int, matches: Int): Int =
    if remaining == 0 then matches
    else
      val nextA = (a * generatorAFactor) % generatorAModulus
      val nextB = (b * generatorBFactor) % generatorAModulus
      val increment = if (nextA & lowestBitsMask) == (nextB & lowestBitsMask) then 1 else 0
      loop(nextA, nextB, remaining - 1, matches + increment)
  end loop

  loop(input.generatorA, input.generatorB, pairs, 0)

end countMatches

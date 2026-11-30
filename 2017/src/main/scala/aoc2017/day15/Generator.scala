package aoc2017.day15

val generatorAModulus: Long = 2147483647L
val generatorAFactor: Long = 16807L
val generatorBFactor: Long = 48271L
val lowestBitsMask: Long = 0xffffL

/** Count how many of the first `pairs` generator values match in their lowest 16 bits. */
def countMatches(
    input: Input,
    pairs: Int,
    acceptA: Long => Boolean,
    acceptB: Long => Boolean,
): Int =
  @scala.annotation.tailrec
  def loop(a: Long, b: Long, remaining: Int, matches: Int): Int =
    if remaining == 0 then matches
    else
      val nextA = nextAccepted(a, generatorAFactor, acceptA)
      val nextB = nextAccepted(b, generatorBFactor, acceptB)
      val increment = if (nextA & lowestBitsMask) == (nextB & lowestBitsMask) then 1 else 0
      loop(nextA, nextB, remaining - 1, matches + increment)
  end loop

  loop(input.generatorA, input.generatorB, pairs, 0)

end countMatches

private def nextAccepted(value: Long, factor: Long, accept: Long => Boolean): Long =
  @scala.annotation.tailrec
  def step(current: Long): Long =
    val next = (current * factor) % generatorAModulus
    if accept(next) then next else step(next)

  step(value)

end nextAccepted

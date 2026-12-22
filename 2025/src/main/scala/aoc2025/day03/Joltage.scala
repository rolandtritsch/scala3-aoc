package aoc2025.day03

/** A single battery's joltage rating, validated to the range 1..9. */
opaque type Joltage = Int

object Joltage:

  /** Translate one input digit into a joltage, rejecting anything outside 1..9. */
  def fromDigit(digit: Char): Option[Joltage] = PartialFunction
    .condOpt(digit) { case c if c >= '1' && c <= '9' => c - '0' }

  /** Underlying numeric joltage value. */
  def value(joltage: Joltage): Int = joltage
end Joltage

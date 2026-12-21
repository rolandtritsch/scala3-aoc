package aoc2021.day03

/** A single bit in a diagnostic report number. */
enum Bit:
  case Zero, One
end Bit

/** Parse one binary digit character, rejecting anything other than `0` or `1`. */
private[day03] def parseBit(char: Char): Option[Bit] = PartialFunction.condOpt(char):
  case '0' => Bit.Zero
  case '1' => Bit.One

/** Numeric value of a bit. */
private[day03] def bitValue(bit: Bit): Int = bit match
  case Bit.Zero => 0
  case Bit.One  => 1

/** The opposite bit. */
private[day03] def flipBit(bit: Bit): Bit = bit match
  case Bit.Zero => Bit.One
  case Bit.One  => Bit.Zero

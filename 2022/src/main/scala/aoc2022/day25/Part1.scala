package aoc2022.day25

import scala.annotation.tailrec

/** The SNAFU number Bob accepts: the sum of every fuel requirement, in SNAFU. */
def part1(input: Input): SnafuNumber = toSnafu(input.numbers.map(toDecimal).sum)

/** The decimal value of a SNAFU number, folding from the highest place to the ones place. */
private[day25] def toDecimal(number: SnafuNumber): BigInt =
  number.digits.foldLeft(BigInt(0))((total, digit) => total * 5 + digit.value)

/** The SNAFU number equal to `value`, most significant digit first.
  *
  * Each step picks the balanced digit (-2 .. 2) that matches `value` modulo five, then continues
  * with the exact quotient `(value - digit) / 5`, so digits fall out from the ones place upward and
  * are prepended in reverse order of discovery.
  */
private[day25] def toSnafu(value: BigInt): SnafuNumber =
  @tailrec
  def loop(remaining: BigInt, digits: Seq[SnafuDigit]): SnafuNumber =
    if remaining == 0 then
      SnafuNumber(if digits.isEmpty then Seq(SnafuDigit.Zero) else digits)
    else
      val modulo = (remaining % 5).toInt
      val remainder = if modulo < 0 then modulo + 5 else modulo
      val (digit, digitValue) = remainder match
        case 0 => (SnafuDigit.Zero, 0)
        case 1 => (SnafuDigit.One, 1)
        case 2 => (SnafuDigit.Two, 2)
        case 3 => (SnafuDigit.DoubleMinus, -2)
        case _ => (SnafuDigit.Minus, -1)
      loop((remaining - digitValue) / 5, digit +: digits)
  end loop
  loop(value, Seq.empty)
end toSnafu

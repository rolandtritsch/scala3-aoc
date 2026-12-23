package aoc2026.day07

/** An exact rational number, so the location equations can be solved without rounding.
  *
  * Values are kept in lowest terms with a positive denominator, so equal numbers are equal values;
  * zero is `0/1`.
  */
opaque type Fraction = (BigInt, BigInt)

/** The rational number `0`. */
val zeroFraction: Fraction = (BigInt(0), BigInt(1))

/** The rational number `1`. */
val oneFraction: Fraction = (BigInt(1), BigInt(1))

/** The rational number `value`, with denominator one. */
def wholeFraction(value: BigInt): Fraction = (value, BigInt(1))

/** `left + right`. */
def plus(left: Fraction, right: Fraction): Fraction =
  lowestTerms(left._1 * right._2 + right._1 * left._2, left._2 * right._2)

/** `left - right`. */
def minus(left: Fraction, right: Fraction): Fraction =
  lowestTerms(left._1 * right._2 - right._1 * left._2, left._2 * right._2)

/** `left * right`. */
def times(left: Fraction, right: Fraction): Fraction =
  lowestTerms(left._1 * right._1, left._2 * right._2)

/** `numerator / divisor`; the divisor must not be zero. */
def divide(numerator: Fraction, divisor: Fraction): Fraction =
  require(divisor._1 != BigInt(0), "a fraction's divisor must not be zero")
  lowestTerms(numerator._1 * divisor._2, numerator._2 * divisor._1)

/** The negation of `value`. */
def negated(value: Fraction): Fraction = (-value._1, value._2)

/** Whether `value` is zero. */
def isZero(value: Fraction): Boolean = value._1 == BigInt(0)

/** The whole-number value of `value`, when it has one that fits an `Int`. */
def wholeValue(value: Fraction): Option[Int] = Option
  .when(value._2 == BigInt(1) && value._1.isValidInt)(value._1.toInt)

/** `numerator / denominator` in lowest terms with a positive denominator. */
private def lowestTerms(numerator: BigInt, denominator: BigInt): Fraction =
  val sign = if denominator < BigInt(0) then BigInt(-1) else BigInt(1)
  val divisor = numerator.gcd(denominator)
  ((numerator * sign) / divisor, (denominator * sign) / divisor)

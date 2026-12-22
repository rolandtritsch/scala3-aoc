package aoc2024.day11

import aoc2024.util.AocError

/** Validated Day11 arrangement of engraved stones, in their straight-line order. */
final case class Stones(values: Seq[BigInt])

/** Parse a whitespace-separated list of non-negative integers. */
def parse(filename: String, input: String): Either[AocError, Stones] =
  val tokens = input.trim.split("\\s+").filter(_.nonEmpty).toSeq
  if tokens.isEmpty then Left(AocError.ParseError(filename, "expected at least one stone"))
  else
    tokens.zipWithIndex.foldLeft[Either[AocError, Seq[BigInt]]](Right(Seq.empty)) {
      case (acc, (token, index)) => acc
          .flatMap(values => parseStone(filename, token, index).map(values :+ _))
    }.map(Stones.apply)
end parse

/** Parse one stone value, rejecting anything that is not a plain non-negative integer. */
private def parseStone(filename: String, token: String, index: Int): Either[AocError, BigInt] =
  if token.nonEmpty && token.forall(_.isDigit) then Right(BigInt(token))
  else Left(AocError.ParseError(filename, s"stone ${index + 1}: invalid number '$token'"))

/** Transform every stone once, preserving order. */
def blink(stones: Stones): Stones = Stones(stones.values.flatMap(blinkStone))

/** Apply one blink rule to a single stone. */
def blinkStone(stone: BigInt): Seq[BigInt] =
  if stone == 0 then Seq(BigInt(1))
  else
    val digits = stone.toString
    if digits.length % 2 == 0 then splitDigits(digits) else Seq(stone * 2024)

/** Split an even-length digit string into its two engraved halves. */
private def splitDigits(digits: String): Seq[BigInt] =
  val half = digits.length / 2
  Seq(BigInt(digits.take(half)), BigInt(digits.drop(half)))

/** Blink the given number of times, one step at a time. */
def blinkTimes(stones: Stones, times: Int): Stones = (0 until times)
  .foldLeft(stones)((current, _) => blink(current))

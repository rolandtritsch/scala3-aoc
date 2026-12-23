package aoc2026.day08

import scala.annotation.tailrec

import aoc2026.util.AocError

/** Letters the security protocol adds in front of the password start. */
private val protocolStartOffset: Long = 100000000000000L

/** The password selected from the seed extended past the shifted start. */
def part2(puzzle: Puzzle): Either[AocError, String] =
  val start = passwordStartValue(puzzle.passwordStart).toLong + protocolStartOffset
  val length = passwordLengthValue(puzzle.passwordLength)
  letters(seedText(puzzle.seed), start, length).map(_.mkString)

/** The `length` letters starting at the 1-based `start` of the extended seed. */
private def letters(seed: String, start: Long, length: Int): Either[AocError, Seq[Char]] =
  (0 until length).foldLeft[Either[AocError, Seq[Char]]](Right(Seq.empty)) { (acc, offset) =>
    for
      collected <- acc
      letter <- letterAt(seed, start + offset)
    yield collected :+ letter
  }
end letters

/** The letter at a 1-based position of the string the extension algorithm produces.
  *
  * The extended string never needs to be built: position `p` past the seed is the `k`th letter (`k =
  * p - length before step N`) of the block appended at step N, which is the `(2N - k)`th letter of
  * the shorter string that step N copied from. Each lookup therefore shrinks to an earlier position
  * until it lands inside the seed.
  */
@tailrec
private def letterAt(seed: String, position: Long): Either[AocError, Char] =
  val seedLength = seed.length.toLong
  if position <= 0 then
    Left(AocError.ValidationError(s"position $position is not inside the extended string"))
  else if position <= seedLength then Right(seed.charAt((position - 1).toInt))
  else
    val step = stepContaining(seedLength, position, 0, upperStep(seedLength, position, 1))
    val before = lengthAfter(seedLength, step - 1)
    if before < 2 * step - 1 then
      Left(AocError.ValidationError(s"seed is too short to copy $step letters at step $step"))
    else letterAt(seed, 2 * step - (position - before))
end letterAt

/** Letters in the string after `steps` extension steps: the seed plus `1 + ... + steps`. */
private def lengthAfter(seedLength: Long, steps: Long): Long = seedLength + steps * (steps + 1) / 2

/** A step count whose string is at least `position` letters long. */
@tailrec
private def upperStep(seedLength: Long, position: Long, step: Long): Long =
  if lengthAfter(seedLength, step) >= position then step
  else upperStep(seedLength, position, step * 2)

/** The smallest step whose string is at least `position` letters long. */
@tailrec
private def stepContaining(seedLength: Long, position: Long, low: Long, high: Long): Long =
  if low >= high then low
  else
    val middle = low + (high - low) / 2
    if lengthAfter(seedLength, middle) >= position then
      stepContaining(seedLength, position, low, middle)
    else stepContaining(seedLength, position, middle + 1, high)
end stepContaining

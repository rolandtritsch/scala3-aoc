package aoc2026.day08

import scala.annotation.tailrec

import aoc2026.util.AocError

/** Grow the seed until the string is at least `needed` letters long. */
def extend(seed: Seed, needed: Int): Either[AocError, String] = grow(seedText(seed), 1, needed)

/** The password: `passwordLength` letters starting at the 1-based `passwordStart`. */
def password(puzzle: Puzzle): Either[AocError, String] =
  val start = passwordStartValue(puzzle.passwordStart)
  val length = passwordLengthValue(puzzle.passwordLength)
  val needed = start - 1 + length
  extend(puzzle.seed, needed).map(_.slice(start - 1, needed))

/** Apply extension steps starting at `step` until the string is long enough. */
@tailrec
private def grow(current: String, step: Int, needed: Int): Either[AocError, String] =
  if current.length >= needed then Right(current)
  else
    val chunkStart = step - 1
    val chunk = current.slice(chunkStart, chunkStart + step)
    if chunk.length < step then
      Left(AocError.ValidationError(s"seed is too short to copy $step letters at step $step"))
    else grow(current + chunk.reverse, step + 1, needed)
end grow

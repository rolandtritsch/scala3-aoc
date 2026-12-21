package aoc2021.day24

import aoc2021.util.AocError

/** The largest model number MONAD accepts, which is the number that leaves `z` at zero. */
def part1(program: Program): Either[AocError, Long] = findModelNumber(program, descending = true)
  .flatMap {
    case Some(number) => Right(number)
    case None         => Left(AocError.ValidationError("MONAD accepts no model number"))
  }

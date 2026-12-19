package aoc2019.day01

import aoc2019.util.AocError

/** The mass of a single module. */
opaque type Mass = Int

object Mass:
  def apply(value: Int): Mass = value

  extension (mass: Mass) def value: Int = mass
end Mass

/** The complete set of module masses for one puzzle input. */
final case class Input(masses: Seq[Mass])

/** Parse each line as a positive integer mass; reject blank or non-numeric lines. */
def parse(filename: String, input: String): Either[AocError, Input] = input.linesIterator
  .zipWithIndex
  .foldLeft[Either[AocError, Seq[Mass]]](Right(Seq.empty)) { case (result, (line, index)) =>
    for
      masses <- result
      mass <- parseMass(filename, line, index + 1)
    yield mass +: masses
  }.map(masses => Input(masses.reverse))
end parse

private def parseMass(filename: String, line: String, lineNum: Int): Either[AocError, Mass] =
  val trimmed = line.trim
  if trimmed.isEmpty then Left(AocError.ParseError(filename, s"line $lineNum: empty line"))
  else
    trimmed.toIntOption.map(Mass.apply)
      .toRight(AocError.ParseError(filename, s"line $lineNum: not a valid integer: $line"))
end parseMass

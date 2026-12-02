package aoc2018.day11

import aoc2018.util.AocError

/** A grid serial number identifying which fuel-cell power grid is in use. */
opaque type SerialNumber = Int

/** Parse the single non-negative serial number in the input file. */
def parse(filename: String, input: String): Either[AocError, SerialNumber] =
  val lines = input.linesIterator.map(_.trim).filter(_.nonEmpty).toSeq
  if lines.size != 1 then
    Left(AocError.ParseError(filename, "expected a single grid serial number"))
  else
    lines.head.toIntOption.filter(_ >= 0).toRight(AocError.ParseError(
      filename,
      s"expected a non-negative grid serial number: ${lines.head}",
    ))
end parse

private[day11] def serialValue(serial: SerialNumber): Int = serial

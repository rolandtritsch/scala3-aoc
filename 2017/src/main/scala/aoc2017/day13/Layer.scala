package aoc2017.day13

import aoc2017.util.AocError

final case class Layer(depth: Int, range: Int)

object Layer:

  def parse(line: String, lineNumber: Int): Either[AocError, Layer] =
    val parts = line.split(":").map(_.trim)
    if parts.length != 2 then
      Left(
        AocError
          .ParseError("Day13", s"line $lineNumber: expected 'depth: range' format, got '$line'")
      )
    else
      for
        depth <- parseInt(parts(0), "depth")
        range <- parseInt(parts(1), "range")
        _ <- validateRange(range)
      yield Layer(depth, range)
  end parse

  private def parseInt(str: String, context: String): Either[AocError, Int] = scala.util
    .Try(str.toInt).toEither.left.map(_ => AocError.ParseError("Day13", s"invalid $context: $str"))

  private def validateRange(range: Int): Either[AocError, Unit] =
    if range < 1 then Left(AocError.ParseError("Day13", s"range must be at least 1, got $range"))
    else Right(())

end Layer

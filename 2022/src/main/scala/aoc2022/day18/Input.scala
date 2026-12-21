package aoc2022.day18

import aoc2022.util.AocError

/** The validated scan of the lava droplet. */
final case class Input(cubes: Seq[Cube])
end Input

/** Parse one `x,y,z` cube position per line. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one cube"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Cube]]](Right(Seq.empty)) {
      case (result, (line, index)) =>
        for
          cubes <- result
          cube <- parseLine(filename, line.trim, index + 1)
          _ <- Either.cond(
            !cubes.contains(cube),
            (),
            AocError.ParseError(filename, s"line ${index + 1}: duplicate cube $cube"),
          )
        yield cubes :+ cube
    }.map(cubes => Input(cubes))
end parse

private def parseLine(filename: String, line: String, lineNumber: Int): Either[AocError, Cube] =
  line.split(",", -1).toSeq.map(_.trim) match
    case Seq(xs, ys, zs) =>
      for
        x <- parseCoordinate(filename, lineNumber, xs)
        y <- parseCoordinate(filename, lineNumber, ys)
        z <- parseCoordinate(filename, lineNumber, zs)
      yield Cube(x, y, z)
    case _ => Left(AocError.ParseError(filename, s"line $lineNumber: expected x,y,z: '$line'"))
end parseLine

private def parseCoordinate(
    filename: String,
    lineNumber: Int,
    token: String,
): Either[AocError, Int] = token.toIntOption
  .toRight(AocError.ParseError(filename, s"line $lineNumber: invalid coordinate: '$token'"))
end parseCoordinate

package aoc2022.day15

import aoc2022.util.AocError

/** The validated sensor report. */
final case class Input(sensors: Seq[Sensor])
end Input

/** The known closest beacon for each sensor. */
def beacons(input: Input): Seq[Position] = input.sensors.map(_.closestBeacon)

private val sensorLine =
  """Sensor at x=(-?\d+), y=(-?\d+): closest beacon is at x=(-?\d+), y=(-?\d+)""".r

/** Parse one sensor report per line. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one sensor report"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Sensor]]](Right(Seq.empty)) {
      case (result, (line, index)) =>
        for
          sensors <- result
          sensor <- parseLine(filename, line.trim, index + 1)
        yield sensors :+ sensor
    }.map(Input(_))
end parse

private def parseLine(filename: String, line: String, lineNumber: Int): Either[AocError, Sensor] =
  line match
    case sensorLine(sx, sy, bx, by) =>
      for
        sensorX <- parseCoordinate(filename, lineNumber, sx)
        sensorY <- parseCoordinate(filename, lineNumber, sy)
        beaconX <- parseCoordinate(filename, lineNumber, bx)
        beaconY <- parseCoordinate(filename, lineNumber, by)
      yield Sensor(Position(sensorX, sensorY), Position(beaconX, beaconY))
    case _ =>
      Left(AocError.ParseError(filename, s"line $lineNumber: expected a sensor report: '$line'"))
end parseLine

private def parseCoordinate(
    filename: String,
    lineNumber: Int,
    token: String,
): Either[AocError, Long] = token.toLongOption
  .toRight(AocError.ParseError(filename, s"line $lineNumber: invalid coordinate: '$token'"))
end parseCoordinate

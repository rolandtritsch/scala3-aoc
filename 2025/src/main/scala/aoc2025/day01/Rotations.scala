package aoc2025.day01

import aoc2025.util.AocError

/** Parse one rotation per non-blank line, e.g. `L68` or `R48`. */
def parse(filename: String, input: String): Either[AocError, Seq[Rotation]] =
  val lines = input.linesIterator.filter(_.trim.nonEmpty).toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one rotation"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Rotation]]](Right(Seq.empty)) {
      case (acc, (line, index)) => acc
          .flatMap(rotations => parseLine(filename, index + 1, line).map(rotations :+ _))
    }
end parse

/** Turn the dial at `position` by one rotation, wrapping across 0..99. */
def rotate(position: Int, rotation: Rotation): Int =
  val delta = rotation.direction match
    case Direction.Left  => -rotation.distance
    case Direction.Right => rotation.distance
  Math.floorMod(position + delta, 100)

/** Parse one line into a direction and a non-negative click distance. */
private def parseLine(filename: String, lineNumber: Int, line: String): Either[AocError, Rotation] =
  val text = line.trim
  val direction = PartialFunction.condOpt(text.headOption) {
    case Some('L') => Direction.Left
    case Some('R') => Direction.Right
  }
  val distanceText = text.drop(1)
  (direction, parseDistance(filename, lineNumber, distanceText)) match
    case (Some(dir), Right(distance)) => Right(Rotation(dir, distance))
    case (None, _)                    =>
      Left(AocError.ParseError(filename, s"line $lineNumber: expected direction L or R in '$text'"))
    case (_, Left(error)) => Left(error)
end parseLine

/** Parse the click count following the direction character. */
private def parseDistance(filename: String, lineNumber: Int, text: String): Either[AocError, Int] =
  text.toIntOption.filter(_ >= 0)
    .toRight(AocError.ParseError(filename, s"line $lineNumber: invalid distance '$text'"))

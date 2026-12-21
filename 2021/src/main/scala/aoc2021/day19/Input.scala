package aoc2021.day19

import aoc2021.util.AocError

/** A validated Day19 input: every scanner's report. */
final case class Input(scanners: Seq[ScannerReport])
end Input

/** Parse scanner blocks separated by blank lines. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val blocks = splitScannerBlocks(input.linesIterator.map(_.trim).toSeq)
  if blocks.isEmpty then Left(AocError.ParseError(filename, "expected at least one scanner report"))
  else
    blocks.zipWithIndex.foldLeft[Either[AocError, Seq[ScannerReport]]](Right(Vector.empty)) {
      case (result, (lines, index)) =>
        for
          reports <- result
          report <- parseScannerBlock(filename, lines, index + 1)
        yield reports :+ report
    }.map(reports => Input(reports))
end parse

private def splitScannerBlocks(lines: Seq[String]): Seq[Seq[String]] =
  val (blocks, current) = lines.foldLeft((Vector.empty[Vector[String]], Vector.empty[String])) {
    case ((finished, open), line) =>
      if line.isEmpty then
        if open.isEmpty then (finished, open) else (finished :+ open, Vector.empty[String])
      else (finished, open :+ line)
  }
  if current.isEmpty then blocks.toSeq else (blocks :+ current).toSeq
end splitScannerBlocks

private def parseScannerBlock(
    filename: String,
    lines: Seq[String],
    blockNumber: Int,
): Either[AocError, ScannerReport] = lines match
  case header +: beaconLines =>
    for
      _ <- validateHeader(filename, header, blockNumber)
      beacons <- parseBeacons(filename, beaconLines, blockNumber)
    yield ScannerReport(beacons)
  case Seq() => Left(AocError.ParseError(filename, s"scanner block $blockNumber is empty"))
end parseScannerBlock

private val headerPrefix = "--- scanner "
private val headerSuffix = " ---"

private def validateHeader(
    filename: String,
    line: String,
    blockNumber: Int,
): Either[AocError, Unit] =
  val valid = line.startsWith(headerPrefix) && line.endsWith(headerSuffix) && {
    val numberText = line.substring(headerPrefix.length, line.length - headerSuffix.length)
    numberText.nonEmpty && numberText.forall(_.isDigit)
  }
  if valid then Right(())
  else
    Left(AocError.ParseError(
      filename,
      s"scanner block $blockNumber: expected '--- scanner N ---', found '$line'",
    ))
end validateHeader

private def parseBeacons(
    filename: String,
    lines: Seq[String],
    blockNumber: Int,
): Either[AocError, Seq[Point3]] =
  if lines.isEmpty then
    Left(AocError.ParseError(filename, s"scanner block $blockNumber has no beacons"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Point3]]](Right(Vector.empty)) {
      case (result, (line, index)) =>
        for
          beacons <- result
          point <- parsePoint(filename, line, blockNumber, index + 1)
        yield beacons :+ point
    }
end parseBeacons

private def parsePoint(
    filename: String,
    line: String,
    blockNumber: Int,
    lineNumber: Int,
): Either[AocError, Point3] = line.split(",", -1).toSeq match
  case Seq(xText, yText, zText) =>
    for
      x <- parseCoordinate(filename, xText, blockNumber, lineNumber)
      y <- parseCoordinate(filename, yText, blockNumber, lineNumber)
      z <- parseCoordinate(filename, zText, blockNumber, lineNumber)
    yield Point3(x, y, z)
  case _ => Left(AocError.ParseError(
      filename,
      s"scanner block $blockNumber line $lineNumber: expected 'x,y,z', found '$line'",
    ))
end parsePoint

private def parseCoordinate(
    filename: String,
    text: String,
    blockNumber: Int,
    lineNumber: Int,
): Either[AocError, Int] = text.toIntOption.toRight(AocError.ParseError(
  filename,
  s"scanner block $blockNumber line $lineNumber: invalid coordinate '$text'",
))
end parseCoordinate

package aoc2023.day13

import aoc2023.util.AocError

/** Parse and validate every blank-line-separated mirror pattern. */
def parse(filename: String, input: String): Either[AocError, Seq[Pattern]] =
  val blocks = splitBlocks(input.linesIterator.toVector)
  if blocks.isEmpty then Left(AocError.ParseError(filename, "expected at least one pattern"))
  else
    blocks.zipWithIndex.foldLeft[Either[AocError, Seq[Pattern]]](Right(Seq.empty)) {
      case (acc, (lines, index)) =>
        for
          parsed <- acc
          pattern <- parsePattern(filename, lines, index + 1)
        yield parsed :+ pattern
    }
end parse

/** Group consecutive non-blank lines into pattern blocks. */
private def splitBlocks(lines: Vector[String]): Vector[Vector[String]] =
  val (blocks, current) = lines
    .foldLeft((Vector.empty[Vector[String]], Vector.empty[String])) { case ((done, block), line) =>
      if line.trim.isEmpty then
        if block.isEmpty then (done, block) else (done :+ block, Vector.empty)
      else (done, block :+ line)
    }
  if current.isEmpty then blocks else blocks :+ current
end splitBlocks

/** Validate one pattern block as a rectangular ash/rock grid. */
private def parsePattern(
    filename: String,
    lines: Vector[String],
    patternNumber: Int,
): Either[AocError, Pattern] =
  val width = lines.head.length
  if lines.exists(_.length != width) then
    Left(AocError.ParseError(filename, s"pattern $patternNumber: rows must have equal length"))
  else if lines.exists(_.exists(cell => cell != '.' && cell != '#')) then
    Left(AocError.ParseError(filename, s"pattern $patternNumber: expected only '.' and '#'"))
  else Right(Pattern(lines))
end parsePattern

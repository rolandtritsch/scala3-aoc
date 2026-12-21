package aoc2023.day12

import aoc2023.util.AocError

private val springsByChar: Map[Char, SpringState] =
  Map('.' -> SpringState.Operational, '#' -> SpringState.Damaged, '?' -> SpringState.Unknown)

/** Parse and validate every condition record from raw input. */
def parse(filename: String, input: String): Either[AocError, Seq[ConditionRecord]] =
  val records = input.linesIterator.zipWithIndex
    .foldLeft[Either[AocError, Seq[ConditionRecord]]](Right(Seq.empty)) {
      case (acc, (raw, index)) =>
        val lineNumber = index + 1
        val line = raw.trim
        if line.isEmpty then acc
        else
          for
            parsed <- acc
            record <- parseLine(filename, line, lineNumber)
          yield parsed :+ record
    }
  records.flatMap { parsed =>
    if parsed.isEmpty then
      Left(AocError.ParseError(filename, "expected at least one condition record"))
    else Right(parsed)
  }
end parse

/** Parse one `pattern groups` record line. */
private def parseLine(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, ConditionRecord] = line.split("\\s+").toSeq match
  case Seq(patternToken, groupToken) =>
    for
      springs <- parseSprings(filename, patternToken, lineNumber)
      groups <- parseGroups(filename, groupToken, lineNumber)
    yield ConditionRecord(springs, groups)
  case _ =>
    Left(AocError.ParseError(filename, s"line $lineNumber: expected 'pattern groups': $line"))
end parseLine

/** Translate every spring character into its recorded state. */
private def parseSprings(
    filename: String,
    raw: String,
    lineNumber: Int,
): Either[AocError, Seq[SpringState]] = raw.zipWithIndex
  .foldLeft[Either[AocError, Seq[SpringState]]](Right(Seq.empty)) { case (acc, (char, column)) =>
    for
      springs <- acc
      state <- springsByChar.get(char).toRight(AocError.ParseError(
        filename,
        s"line $lineNumber, column ${column + 1}: invalid spring state '$char'",
      ))
    yield springs :+ state
  }
end parseSprings

/** Parse a comma-separated list of damaged group sizes. */
private def parseGroups(
    filename: String,
    raw: String,
    lineNumber: Int,
): Either[AocError, Seq[Int]] = raw.split(",").toSeq
  .foldLeft[Either[AocError, Seq[Int]]](Right(Seq.empty)) { case (acc, token) =>
    for
      groups <- acc
      group <- parseGroup(filename, token, lineNumber)
    yield groups :+ group
  }
end parseGroups

/** Parse one positive damaged group size. */
private def parseGroup(filename: String, raw: String, lineNumber: Int): Either[AocError, Int] =
  raw.toIntOption match
    case Some(group) if group > 0 => Right(group)
    case _ => Left(AocError.ParseError(filename, s"line $lineNumber: invalid damaged group: $raw"))

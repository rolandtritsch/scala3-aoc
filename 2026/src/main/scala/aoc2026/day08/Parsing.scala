package aoc2026.day08

import aoc2026.util.AocError

/** Parse the seed and password parameters, ignoring blank lines. */
def parse(filename: String, input: String): Either[AocError, Puzzle] =
  val lines = input.linesIterator.zipWithIndex.map((line, index) => (line.trim, index + 1))
    .filter((line, _) => line.nonEmpty).toSeq
  lines.foldLeft[Either[AocError, Fields]](Right(Fields(None, None, None))) {
    case (acc, (line, lineNumber)) => acc.flatMap(fields =>
        parseLine(filename, lineNumber, line)
          .flatMap(setting => applySetting(filename, lineNumber, fields, setting))
      )
  }.flatMap(fields => buildPuzzle(filename, fields))
end parse

/** Parse one non-blank `Label: value` line. */
private def parseLine(filename: String, lineNumber: Int, line: String): Either[AocError, Setting] =
  line.split(":", -1).toSeq match
    case Seq(label, rawValue) =>
      val key = label.trim
      val value = rawValue.trim
      key match
        case "Seed"           => parseSeed(filename, lineNumber, value).map(Setting.SeedValue.apply)
        case "Password start" => parsePositive(filename, lineNumber, value)
            .map(start => Setting.StartValue(passwordStart(start)))
        case "Password length" => parsePositive(filename, lineNumber, value)
            .map(length => Setting.LengthValue(passwordLength(length)))
        case _ => Left(AocError.ParseError(filename, s"line $lineNumber: unknown field '$key'"))
    case _ =>
      Left(AocError.ParseError(filename, s"line $lineNumber: expected 'Label: value', got '$line'"))
end parseLine

/** Add one parsed setting to the collected fields, rejecting duplicates. */
private def applySetting(
    filename: String,
    lineNumber: Int,
    fields: Fields,
    setting: Setting,
): Either[AocError, Fields] = setting match
  case Setting.SeedValue(value) => fields.seed match
      case Some(_) =>
        Left(AocError.ParseError(filename, s"line $lineNumber: duplicate 'Seed' field"))
      case None => Right(fields.copy(seed = Some(value)))
  case Setting.StartValue(value) => fields.passwordStart match
      case Some(_) =>
        Left(AocError.ParseError(filename, s"line $lineNumber: duplicate 'Password start' field"))
      case None => Right(fields.copy(passwordStart = Some(value)))
  case Setting.LengthValue(value) => fields.passwordLength match
      case Some(_) =>
        Left(AocError.ParseError(filename, s"line $lineNumber: duplicate 'Password length' field"))
      case None => Right(fields.copy(passwordLength = Some(value)))
end applySetting

/** Require every parameter to be present and build the puzzle. */
private def buildPuzzle(filename: String, fields: Fields): Either[AocError, Puzzle] =
  for
    parsedSeed <- fields.seed.toRight(AocError.ParseError(filename, "missing 'Seed' field"))
    parsedStart <- fields.passwordStart
      .toRight(AocError.ParseError(filename, "missing 'Password start' field"))
    parsedLength <- fields.passwordLength
      .toRight(AocError.ParseError(filename, "missing 'Password length' field"))
  yield Puzzle(parsedSeed, parsedStart, parsedLength)
end buildPuzzle

/** Parse a non-empty string of lowercase letters as a seed. */
private def parseSeed(filename: String, lineNumber: Int, value: String): Either[AocError, Seed] =
  if value.nonEmpty && value.forall(character => character.isLetter && character.isLower) then
    Right(seed(value))
  else Left(AocError.ParseError(filename, s"line $lineNumber: invalid seed '$value'"))

/** Parse a strictly positive decimal integer. */
private def parsePositive(filename: String, lineNumber: Int, value: String): Either[AocError, Int] =
  if value.nonEmpty && value.forall(_.isDigit) then
    value.toIntOption.filter(_ > 0).toRight(
      AocError.ParseError(filename, s"line $lineNumber: expected a positive integer, got '$value'")
    )
  else
    Left(
      AocError.ParseError(filename, s"line $lineNumber: expected a positive integer, got '$value'")
    )
end parsePositive

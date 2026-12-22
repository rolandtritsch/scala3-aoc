package aoc2025.day10

import aoc2025.util.AocError

/** Parse every machine line into its light diagram, buttons, and joltage requirements. */
def parse(filename: String, input: String): Either[AocError, Factory] =
  val lines = input.linesIterator.toSeq.reverse.dropWhile(_.isBlank).reverse
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one machine"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Machine]]](Right(Seq.empty)) {
      case (acc, (line, index)) => acc
          .flatMap(machines => parseMachine(filename, index + 1, line).map(machines :+ _))
    }.map(Factory(_))
end parse

/** Parse one machine line: `[diagram] (button)... {joltages}`. */
private def parseMachine(
    filename: String,
    lineNumber: Int,
    line: String,
): Either[AocError, Machine] =
  val trimmed = line.trim
  val diagramEnd = trimmed.indexOf(']')
  if !trimmed.startsWith("[") || diagramEnd < 0 then
    Left(AocError.ParseError(
      filename,
      s"line $lineNumber: expected indicator diagram in [...], got '$trimmed'",
    ))
  else
    val diagramText = trimmed.slice(1, diagramEnd)
    val rest = trimmed.drop(diagramEnd + 1).trim
    val joltageStart = rest.lastIndexOf('{')
    if joltageStart < 0 || !rest.endsWith("}") then
      Left(
        AocError.ParseError(filename, s"line $lineNumber: expected joltage requirements in {...}")
      )
    else
      for
        diagram <- parseDiagram(filename, lineNumber, diagramText)
        buttons <-
          parseButtons(filename, lineNumber, rest.take(joltageStart).trim, diagram.lights.length)
        joltages <-
          parseJoltages(filename, lineNumber, rest.slice(joltageStart + 1, rest.length - 1))
      yield Machine(diagram, buttons, joltages)
end parseMachine

/** Parse the `[.#]` diagram into one boolean per light, rejecting unknown characters. */
private def parseDiagram(
    filename: String,
    lineNumber: Int,
    text: String,
): Either[AocError, LightDiagram] =
  if text.isEmpty then
    Left(AocError.ParseError(filename, s"line $lineNumber: empty indicator diagram"))
  else
    text.zipWithIndex.collectFirst {
      case (character, index) if character != '.' && character != '#' => (character, index)
    } match
      case Some((character, index)) => Left(AocError.ParseError(
          filename,
          s"line $lineNumber, diagram column ${index + 1}: invalid light character '$character'",
        ))
      case None => Right(LightDiagram(text.map(_ == '#')))
end parseDiagram

/** Parse the whitespace-separated parenthesized buttons, requiring at least one. */
private def parseButtons(
    filename: String,
    lineNumber: Int,
    text: String,
    lightCount: Int,
): Either[AocError, Seq[Button]] =
  if text.isEmpty then
    Left(AocError.ParseError(filename, s"line $lineNumber: expected at least one button"))
  else
    text.split("\\s+").toSeq.foldLeft[Either[AocError, Seq[Button]]](Right(Seq.empty)) {
      (acc, token) =>
        acc.flatMap(buttons =>
          parseButton(filename, lineNumber, token, lightCount).map(buttons :+ _)
        )
    }
end parseButtons

/** Parse one `(i,j)` button, validating its light indices. */
private def parseButton(
    filename: String,
    lineNumber: Int,
    token: String,
    lightCount: Int,
): Either[AocError, Button] =
  if !token.startsWith("(") || !token.endsWith(")") || token.length < 3 then
    Left(AocError.ParseError(filename, s"line $lineNumber: invalid button '$token'"))
  else
    parseIndices(filename, lineNumber, token.slice(1, token.length - 1)) match
      case Left(error)                                                 => Left(error)
      case Right(indices) if indices.distinct.length != indices.length =>
        Left(AocError.ParseError(filename, s"line $lineNumber: button '$token' repeats a light"))
      case Right(indices) => indices.find(index => index >= lightCount) match
          case Some(index) => Left(AocError.ParseError(
              filename,
              s"line $lineNumber: button '$token' references unknown light $index",
            ))
          case None => Right(Button(indices))
end parseButton

/** Parse a comma-separated list of light indices, rejecting empty or invalid entries. */
private def parseIndices(
    filename: String,
    lineNumber: Int,
    text: String,
): Either[AocError, Seq[Int]] =
  if text.isEmpty then Left(AocError.ParseError(filename, s"line $lineNumber: empty button wiring"))
  else
    text.split(",", -1).toSeq.foldLeft[Either[AocError, Seq[Int]]](Right(Seq.empty)) { (acc, token) =>
      acc.flatMap(indices => parseNonNegativeInt(filename, lineNumber, token).map(indices :+ _))
    }
end parseIndices

/** Parse the comma-separated joltage requirements, requiring at least one value. */
private def parseJoltages(
    filename: String,
    lineNumber: Int,
    text: String,
): Either[AocError, Seq[Int]] =
  if text.isEmpty then
    Left(AocError.ParseError(filename, s"line $lineNumber: empty joltage requirements"))
  else
    text.split(",", -1).toSeq.foldLeft[Either[AocError, Seq[Int]]](Right(Seq.empty)) { (acc, token) =>
      acc.flatMap(values => parseNonNegativeInt(filename, lineNumber, token).map(values :+ _))
    }
end parseJoltages

/** Parse one non-negative decimal integer. */
private def parseNonNegativeInt(
    filename: String,
    lineNumber: Int,
    token: String,
): Either[AocError, Int] =
  if token.isEmpty || !token.forall(_.isDigit) then
    Left(AocError.ParseError(filename, s"line $lineNumber: invalid number '$token'"))
  else
    token.toIntOption
      .toRight(AocError.ParseError(filename, s"line $lineNumber: number '$token' out of range"))
end parseNonNegativeInt

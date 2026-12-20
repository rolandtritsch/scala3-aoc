package aoc2020.day21

import aoc2020.util.AocError

private val containsMarker: String = " (contains "

/** Parse every non-empty trimmed line as one food, rejecting malformed syntax. */
def parse(filename: String, input: String): Either[AocError, Input] = input.linesIterator
  .zipWithIndex
  .foldLeft[Either[AocError, Seq[Food]]](Right(Seq.empty)) { case (result, (rawLine, index)) =>
    val line = rawLine.trim
    for
      foods <- result
      food <- parseFood(filename, line, index + 1)
    yield foods :+ food
  }.flatMap { foods =>
    if foods.isEmpty then Left(AocError.ParseError(filename, "expected at least one food"))
    else Right(Input(foods))
  }
end parse

private[day21] def parseFood(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, Food] =
  if line.isEmpty then Left(AocError.ParseError(filename, s"line $lineNumber: empty line"))
  else
    val markerIndex = line.indexOf(containsMarker)
    if markerIndex < 0 then
      if line.contains("(") || line.contains(")") then
        Left(AocError.ParseError(filename, s"line $lineNumber: malformed allergen section"))
      else parseIngredientList(filename, line, lineNumber).map(ings => Food(ings, Seq.empty))
    else
      val ingredientsPart = line.substring(0, markerIndex).trim
      if !line.endsWith(")") then
        Left(AocError.ParseError(filename, s"line $lineNumber: missing closing parenthesis"))
      else
        val allergensPart = line.substring(markerIndex + containsMarker.length, line.length - 1)
        for
          ings <- parseIngredientList(filename, ingredientsPart, lineNumber)
          allergens <- parseAllergenList(filename, allergensPart, lineNumber)
        yield Food(ings, allergens)
end parseFood

private[day21] def parseIngredientList(
    filename: String,
    text: String,
    lineNumber: Int,
): Either[AocError, Seq[Ingredient]] =
  val tokens = text.split("\\s+").toSeq.filter(_.nonEmpty)
  if tokens.isEmpty then
    Left(AocError.ParseError(filename, s"line $lineNumber: expected at least one ingredient"))
  else if tokens.exists(token => token.contains("(") || token.contains(")") || token.contains(","))
  then
    Left(AocError.ParseError(filename, s"line $lineNumber: malformed ingredient name in \"$text\""))
  else Right(tokens.map(ingredient))
end parseIngredientList

private[day21] def parseAllergenList(
    filename: String,
    text: String,
    lineNumber: Int,
): Either[AocError, Seq[Allergen]] =
  val trimmed = text.trim
  if trimmed.isEmpty then
    Left(AocError.ParseError(filename, s"line $lineNumber: empty allergen list"))
  else
    val entries = trimmed.split(",", -1).toSeq.map(_.trim)
    if entries.exists(entry => entry.isEmpty || entry.contains("(") || entry.contains(")")) then
      Left(AocError.ParseError(filename, s"line $lineNumber: malformed allergen list \"$text\""))
    else Right(entries.map(allergen))
end parseAllergenList

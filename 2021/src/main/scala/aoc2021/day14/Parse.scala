package aoc2021.day14

import aoc2021.util.AocError

/** Parse the template line, a blank separator, and one `AB -> C` insertion rule per line. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  lines match
    case Nil                  => Left(AocError.ParseError(filename, "expected a polymer template"))
    case templateLine +: rest =>
      val ruleLines = rest.dropWhile(_.isEmpty)
      for
        template <- parsePolymer(filename, templateLine)
        rules <- parseRules(filename, ruleLines)
      yield Input(template, rules)
end parse

private def parsePolymer(filename: String, line: String): Either[AocError, Seq[Element]] =
  if line.isEmpty then Left(AocError.ParseError(filename, "polymer template must not be empty"))
  else
    line.zipWithIndex.foldLeft[Either[AocError, Seq[Element]]](Right(Seq.empty)) {
      case (result, (char, index)) =>
        for
          elements <- result
          element <- parseElement(char).toRight(
            AocError.ParseError(filename, s"template column ${index + 1}: invalid element '$char'")
          )
        yield elements :+ element
    }
end parsePolymer

private def parseRules(filename: String, lines: Seq[String]): Either[AocError, Map[Pair, Element]] =
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one insertion rule"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Map[Pair, Element]]](Right(Map.empty)) {
      case (result, (line, index)) =>
        for
          rules <- result
          rule <- parseRule(filename, line, index + 1)
          (pair, inserted) = rule
          _ <-
            if rules.contains(pair) then
              Left(AocError.ParseError(filename, s"rule ${index + 1}: duplicate rule for pair"))
            else Right(())
        yield rules.updated(pair, inserted)
    }
end parseRules

private def parseRule(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, (Pair, Element)] = line.split(" -> ", -1).toList match
  case pairText :: insertText :: Nil => (pairText.toList, insertText.toList) match
      case (leftChar :: rightChar :: Nil, insertedChar :: Nil) =>
        for
          left <- parseElement(leftChar).toRight(invalidRule(filename, lineNumber, line))
          right <- parseElement(rightChar).toRight(invalidRule(filename, lineNumber, line))
          inserted <- parseElement(insertedChar).toRight(invalidRule(filename, lineNumber, line))
        yield (Pair(left, right), inserted)
      case _ => Left(invalidRule(filename, lineNumber, line))
  case _ => Left(invalidRule(filename, lineNumber, line))
end parseRule

private def invalidRule(filename: String, lineNumber: Int, line: String): AocError = AocError
  .ParseError(filename, s"rule $lineNumber: expected 'AB -> C', found '$line'")

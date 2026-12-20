package aoc2020.day19

import aoc2020.util.AocError

/** Parse the rule definitions followed by a blank line and the received messages. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = dropTrailingEmpty(input.split("\n", -1).toSeq.map(_.trim))
  val separatorIndex = lines.indexOf("")
  if separatorIndex < 0 then
    Left(AocError.ParseError(filename, "expected a blank line separating rules from messages"))
  else
    val ruleLines = lines.take(separatorIndex).zipWithIndex.map((line, index) => (line, index + 1))
    val messageLines = lines.drop(separatorIndex + 1).zipWithIndex
      .map((line, index) => (line, separatorIndex + index + 2))
    for
      rules <- parseRules(filename, ruleLines)
      _ <- validateRules(filename, rules)
      messages <- parseMessages(filename, messageLines)
    yield Input(rules, messages)
end parse

private def dropTrailingEmpty(lines: Seq[String]): Seq[String] = lines.reverse.dropWhile(_.isEmpty)
  .reverse

private def parseRules(
    filename: String,
    lines: Seq[(String, Int)],
): Either[AocError, Map[Int, Rule]] = lines
  .foldLeft[Either[AocError, Map[Int, Rule]]](Right(Map.empty)) { case (acc, (line, lineNumber)) =>
    for
      rules <- acc
      _ <- validateRuleLine(filename, line, lineNumber)
      parsed <- parseRuleLine(filename, line, lineNumber)
      (id, rule) = parsed
      _ <-
        if rules.contains(id) then
          Left(AocError.ParseError(filename, s"line $lineNumber: duplicate rule $id"))
        else Right(())
    yield rules.updated(id, rule)
  }
end parseRules

private def validateRuleLine(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, Unit] =
  if line.isEmpty then
    Left(AocError.ParseError(filename, s"line $lineNumber: unexpected blank line in rules"))
  else Right(())
end validateRuleLine

private def parseRuleLine(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, (Int, Rule)] =
  val colonIndex = line.indexOf(':')
  if colonIndex <= 0 then
    Left(AocError.ParseError(filename, s"line $lineNumber: expected 'id: body'"))
  else
    val idText = line.take(colonIndex).trim
    val body = line.drop(colonIndex + 1).trim
    for
      id <- parseRuleId(filename, idText, lineNumber)
      rule <- parseRuleBody(filename, body, lineNumber)
    yield (id, rule)
end parseRuleLine

private def parseRuleId(filename: String, text: String, lineNumber: Int): Either[AocError, Int] =
  if text.isEmpty || !text.forall(_.isDigit) then
    Left(AocError.ParseError(filename, s"line $lineNumber: expected numeric rule id, got '$text'"))
  else
    text.toIntOption
      .toRight(AocError.ParseError(filename, s"line $lineNumber: rule id out of range '$text'"))
end parseRuleId

private def parseRuleBody(filename: String, body: String, lineNumber: Int): Either[AocError, Rule] =
  if body.startsWith("\"") || body.endsWith("\"") then parseLiteral(filename, body, lineNumber)
  else if body.isEmpty then
    Left(AocError.ParseError(filename, s"line $lineNumber: rule body is empty"))
  else
    body.split("\\|", -1).toSeq.foldLeft[Either[AocError, Seq[Seq[Int]]]](Right(Seq.empty)) {
      (acc, alternative) =>
        for
          options <- acc
          sequence <- parseSequence(filename, alternative.trim, lineNumber)
        yield options :+ sequence
    }.map(Rule.Alternatives(_))
end parseRuleBody

private def parseLiteral(filename: String, body: String, lineNumber: Int): Either[AocError, Rule] =
  if body.length < 2 || !body.startsWith("\"") || !body.endsWith("\"") then
    Left(AocError.ParseError(filename, s"line $lineNumber: malformed literal '$body'"))
  else
    val symbol = body.slice(1, body.length - 1)
    if symbol.length == 1 then Right(Rule.Literal(symbol.head))
    else
      Left(
        AocError
          .ParseError(filename, s"line $lineNumber: literal must be one character, got '$body'")
      )
end parseLiteral

private def parseSequence(
    filename: String,
    alternative: String,
    lineNumber: Int,
): Either[AocError, Seq[Int]] =
  if alternative.isEmpty then
    Left(AocError.ParseError(filename, s"line $lineNumber: empty rule alternative"))
  else
    alternative.split("\\s+").toSeq.foldLeft[Either[AocError, Seq[Int]]](Right(Seq.empty)) {
      (acc, token) =>
        for
          ids <- acc
          id <- parseRuleId(filename, token, lineNumber)
        yield ids :+ id
    }
end parseSequence

private def parseMessages(
    filename: String,
    lines: Seq[(String, Int)],
): Either[AocError, Seq[String]] =
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one message"))
  else
    lines.foldLeft[Either[AocError, Seq[String]]](Right(Seq.empty)) {
      case (acc, (line, lineNumber)) =>
        for
          messages <- acc
          _ <- validateMessageLine(filename, line, lineNumber)
        yield messages :+ line
    }
end parseMessages

private def validateMessageLine(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, Unit] =
  if line.isEmpty then
    Left(AocError.ParseError(filename, s"line $lineNumber: unexpected blank line in messages"))
  else if !line.forall(character => character >= 'a' && character <= 'z') then
    Left(
      AocError.ParseError(filename, s"line $lineNumber: message contains a non-letter character")
    )
  else Right(())
end validateMessageLine

private def validateRules(filename: String, rules: Map[Int, Rule]): Either[AocError, Unit] =
  if !rules.contains(0) then Left(AocError.ParseError(filename, "rule 0 is required"))
  else
    val missing = rules.toSeq.sortBy(_._1)
      .flatMap((id, rule) => references(rule).filterNot(rules.contains).map(dep => (id, dep)))
      .headOption
    missing match
      case Some((id, dep)) =>
        Left(AocError.ParseError(filename, s"rule $id references unknown rule $dep"))
      case None =>
        if topologicalOrder(rules).length == rules.size then Right(())
        else Left(AocError.ParseError(filename, "rules contain a cycle"))
end validateRules

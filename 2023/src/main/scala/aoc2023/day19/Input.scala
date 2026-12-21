package aoc2023.day19

import aoc2023.util.AocError

/** Parse and validate the workflows and parts from raw input. */
def parse(filename: String, input: String): Either[AocError, SortingSystem] =
  val lines = input.linesIterator.toSeq
  val separator = lines.indexWhere(_.isEmpty)
  if separator < 0 then
    Left(AocError.ParseError(filename, "expected a blank line between workflows and parts"))
  else if separator == 0 then Left(AocError.ParseError(filename, "expected at least one workflow"))
  else
    val workflowLines = lines.take(separator).zipWithIndex
    val partLines = lines.drop(separator + 1).zipWithIndex.map { case (line, index) =>
      (line, index + separator + 1)
    }
    for
      workflows <- parseWorkflows(filename, workflowLines)
      parts <- parseParts(filename, partLines)
      _ <- validateWorkflowReferences(filename, workflows)
    yield SortingSystem(workflows, parts)
end parse

/** Parse every workflow line into a map keyed by workflow name. */
private def parseWorkflows(
    filename: String,
    entries: Seq[(String, Int)],
): Either[AocError, Map[String, Workflow]] = entries
  .foldLeft[Either[AocError, Vector[Workflow]]](Right(Vector.empty)) { case (acc, (line, index)) =>
    for
      parsed <- acc
      workflow <- parseWorkflow(filename, index, line)
    yield parsed :+ workflow
  }.flatMap(workflows => workflowMap(filename, workflows))
end parseWorkflows

/** Index workflows by name, rejecting duplicate workflow names. */
private def workflowMap(
    filename: String,
    workflows: Seq[Workflow],
): Either[AocError, Map[String, Workflow]] = workflows
  .foldLeft[Either[AocError, Map[String, Workflow]]](Right(Map.empty)) { (acc, workflow) =>
    acc.flatMap { map =>
      if map.contains(workflow.name) then
        Left(AocError.ParseError(filename, s"duplicate workflow '${workflow.name}'"))
      else Right(map.updated(workflow.name, workflow))
    }
  }
end workflowMap

/** Parse one `name{rule,rule,...}` workflow line. */
private def parseWorkflow(filename: String, index: Int, line: String): Either[AocError, Workflow] =
  val open = line.indexOf('{')
  if open <= 0 || !line.endsWith("}") then
    Left(AocError.ParseError(filename, s"line ${index + 1}: expected name{rules}"))
  else
    val name = line.substring(0, open)
    if name.exists(c => c.isWhitespace || c == '}' || c == ',') then
      Left(AocError.ParseError(filename, s"line ${index + 1}: invalid workflow name '$name'"))
    else
      val body = line.substring(open + 1, line.length - 1)
      parseRules(filename, index, name, body).map(rules => Workflow(name, rules))
end parseWorkflow

/** Parse and validate a workflow's comma-separated rules. */
private def parseRules(
    filename: String,
    index: Int,
    workflowName: String,
    body: String,
): Either[AocError, Seq[Rule]] =
  if body.isEmpty then
    Left(AocError.ParseError(filename, s"line ${index + 1}: workflow '$workflowName' has no rules"))
  else
    val entries = body.split(",", -1).toSeq
    entries.foldLeft[Either[AocError, Vector[Rule]]](Right(Vector.empty)) { (acc, entry) =>
      for
        parsed <- acc
        rule <- parseRule(filename, index, workflowName, entry)
      yield parsed :+ rule
    }.flatMap(rules => validateLastRule(filename, index, workflowName, rules))
end parseRules

/** A workflow's last rule must be the only unconditional rule. */
private def validateLastRule(
    filename: String,
    index: Int,
    workflowName: String,
    rules: Seq[Rule],
): Either[AocError, Seq[Rule]] =
  val unconditional = rules.zipWithIndex
    .collect { case (rule, position) if rule.condition.isEmpty => position }
  if unconditional != Seq(rules.length - 1) then
    Left(AocError.ParseError(
      filename,
      s"line ${index + 1}: workflow '$workflowName' must end with its only unconditional rule",
    ))
  else Right(rules)
end validateLastRule

/** Parse one rule, with an optional condition before the colon. */
private def parseRule(
    filename: String,
    index: Int,
    workflowName: String,
    entry: String,
): Either[AocError, Rule] =
  val colon = entry.indexOf(':')
  if colon < 0 then
    parseDestination(filename, index, workflowName, entry)
      .map(destination => Rule(None, destination))
  else if entry.indexOf(':', colon + 1) >= 0 then
    Left(AocError.ParseError(filename, s"line ${index + 1}: rule '$entry' has too many colons"))
  else if colon == 0 || colon == entry.length - 1 then
    Left(AocError.ParseError(filename, s"line ${index + 1}: rule '$entry' is incomplete"))
  else
    val conditionText = entry.substring(0, colon)
    val destinationText = entry.substring(colon + 1)
    for
      condition <- parseCondition(filename, index, workflowName, conditionText)
      destination <- parseDestination(filename, index, workflowName, destinationText)
    yield Rule(Some(condition), destination)
end parseRule

/** Parse a `<category><op><threshold>` condition. */
private def parseCondition(
    filename: String,
    index: Int,
    workflowName: String,
    text: String,
): Either[AocError, Condition] =
  if text.length < 3 then
    Left(
      AocError
        .ParseError(filename, s"line ${index + 1}: invalid condition '$text' in '$workflowName'")
    )
  else
    parseCategory(text.charAt(0)) match
      case None => Left(AocError.ParseError(
          filename,
          s"line ${index + 1}: invalid category in condition '$text' of '$workflowName'",
        ))
      case Some(category) => parseOperator(text.charAt(1)) match
          case None => Left(AocError.ParseError(
              filename,
              s"line ${index + 1}: invalid operator in condition '$text' of '$workflowName'",
            ))
          case Some(operator) =>
            val thresholdText = text.substring(2)
            if !thresholdText.forall(_.isDigit) then
              Left(AocError.ParseError(
                filename,
                s"line ${index + 1}: invalid threshold in condition '$text' of '$workflowName'",
              ))
            else
              thresholdText.toIntOption match
                case Some(threshold) => Right(Condition(category, operator, threshold))
                case None            => Left(AocError.ParseError(
                    filename,
                    s"line ${index + 1}: threshold out of range in condition '$text'",
                  ))
end parseCondition

private val operatorBySymbol: Map[Char, Operator] =
  Map('<' -> Operator.Less, '>' -> Operator.Greater)

/** Translate a comparison symbol into its operator. */
private def parseOperator(char: Char): Option[Operator] = operatorBySymbol.get(char)

/** Parse a rule destination: accept, reject, or another workflow name. */
private def parseDestination(
    filename: String,
    index: Int,
    workflowName: String,
    text: String,
): Either[AocError, Destination] = text match
  case "A" => Right(Destination.Accept)
  case "R" => Right(Destination.Reject)
  case ""  => Left(
      AocError
        .ParseError(filename, s"line ${index + 1}: empty destination in workflow '$workflowName'")
    )
  case name if name.exists(c => c.isWhitespace || c == '{' || c == '}') =>
    Left(AocError.ParseError(
      filename,
      s"line ${index + 1}: invalid destination '$name' in workflow '$workflowName'",
    ))
  case name => Right(Destination.Workflow(name))
end parseDestination

/** Parse every part-rating line. */
private def parseParts(filename: String, entries: Seq[(String, Int)]): Either[AocError, Seq[Part]] =
  if entries.isEmpty then Left(AocError.ParseError(filename, "expected at least one part"))
  else
    entries.foldLeft[Either[AocError, Vector[Part]]](Right(Vector.empty)) {
      case (acc, (line, index)) =>
        for
          parsed <- acc
          part <- parsePart(filename, index, line)
        yield parsed :+ part
    }
end parseParts

/** Parse one `{x=...,m=...,a=...,s=...}` part line. */
private def parsePart(filename: String, index: Int, line: String): Either[AocError, Part] =
  if !line.startsWith("{") || !line.endsWith("}") || line.length < 2 then
    Left(AocError.ParseError(filename, s"line ${index + 1}: expected {x=...,m=...,a=...,s=...}"))
  else
    val body = line.substring(1, line.length - 1)
    body.split(",", -1).toSeq.foldLeft[Either[AocError, Map[Category, Int]]](Right(Map.empty)) {
      (acc, entry) =>
        acc.flatMap { ratings =>
          parseRating(filename, index, entry).flatMap { case (category, value) =>
            if ratings.contains(category) then
              Left(
                AocError.ParseError(filename, s"line ${index + 1}: duplicate rating '$category'")
              )
            else Right(ratings.updated(category, value))
          }
        }
    }.flatMap(ratings => buildPart(filename, index, ratings))
end parsePart

/** Build a part once all four categories are present. */
private def buildPart(
    filename: String,
    index: Int,
    ratings: Map[Category, Int],
): Either[AocError, Part] = (
  ratings.get(Category.X),
  ratings.get(Category.M),
  ratings.get(Category.A),
  ratings.get(Category.S),
) match
  case (Some(x), Some(m), Some(a), Some(s)) => Right(Part(x, m, a, s))
  case _                                    => Left(
      AocError.ParseError(filename, s"line ${index + 1}: expected exactly x, m, a, and s ratings")
    )
end buildPart

/** Parse one `category=value` rating entry. */
private def parseRating(
    filename: String,
    index: Int,
    entry: String,
): Either[AocError, (Category, Int)] = entry.split("=", -1).toSeq match
  case Seq(key, valueText) =>
    if key.length != 1 then
      Left(AocError.ParseError(filename, s"line ${index + 1}: invalid rating category '$key'"))
    else
      parseCategory(key.charAt(0)) match
        case None =>
          Left(AocError.ParseError(filename, s"line ${index + 1}: invalid rating category '$key'"))
        case Some(category) =>
          if valueText.isEmpty || !valueText.forall(_.isDigit) then
            Left(
              AocError.ParseError(filename, s"line ${index + 1}: invalid rating value '$valueText'")
            )
          else
            valueText.toIntOption match
              case Some(value) => Right((category, value))
              case None        => Left(AocError.ParseError(
                  filename,
                  s"line ${index + 1}: rating value '$valueText' out of range",
                ))
  case _ =>
    Left(AocError.ParseError(filename, s"line ${index + 1}: expected category=value, got '$entry'"))
end parseRating

/** Check that every workflow target exists, that `in` exists, and that the graph is acyclic. */
private def validateWorkflowReferences(
    filename: String,
    workflows: Map[String, Workflow],
): Either[AocError, Unit] =
  val references = workflows.values.toSeq.flatMap { workflow =>
    workflow.rules.flatMap { rule =>
      rule.destination match
        case Destination.Workflow(name) => Some((workflow.name, name))
        case Destination.Accept         => None
        case Destination.Reject         => None
    }
  }
  references.find { case (_, target) => !workflows.contains(target) } match
    case Some((source, target)) => Left(
        AocError.ParseError(filename, s"workflow '$source' references unknown workflow '$target'")
      )
    case None =>
      if !workflows.contains("in") then
        Left(AocError.ParseError(filename, "missing start workflow 'in'"))
      else validateAcyclic(filename, workflows)
end validateWorkflowReferences

/** Reject workflow graphs containing a cycle, which could loop forever. */
private def validateAcyclic(
    filename: String,
    workflows: Map[String, Workflow],
): Either[AocError, Unit] =
  def nextWorkflows(workflow: Workflow): Seq[String] = workflow.rules.flatMap { rule =>
    rule.destination match
      case Destination.Workflow(name) => Some(name)
      case Destination.Accept         => None
      case Destination.Reject         => None
  }
  end nextWorkflows

  def visit(
      name: String,
      visiting: Set[String],
      visited: Set[String],
  ): Either[AocError, Set[String]] =
    if visited.contains(name) then Right(visited)
    else if visiting.contains(name) then
      Left(AocError.ParseError(filename, s"workflow cycle detected at '$name'"))
    else
      workflows.get(name) match
        case None           => Right(visited)
        case Some(workflow) => nextWorkflows(workflow)
            .foldLeft[Either[AocError, Set[String]]](Right(visited)) { (acc, next) =>
              acc.flatMap(done => visit(next, visiting + name, done))
            }.map(_ + name)
  end visit

  workflows.keys.toSeq.foldLeft[Either[AocError, Set[String]]](Right(Set.empty)) { (acc, name) =>
    acc.flatMap(visited => visit(name, Set.empty, visited))
  }.map(_ => ())
end validateAcyclic

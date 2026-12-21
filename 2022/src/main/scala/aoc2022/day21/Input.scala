package aoc2022.day21

import scala.annotation.tailrec

import aoc2022.util.AocError

/** The validated monkey jobs keyed by name.
  *
  * Uses an immutable `Map` for O(1) dependency lookup while evaluating the graph.
  */
final case class Input(monkeys: Map[MonkeyName, Job])
end Input

/** Parse one monkey job per line and validate names, references, acyclicity, and `root`. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one monkey job"))
  else
    for
      entries <- parseEntries(filename, lines)
      monkeys <- buildInput(filename, entries)
    yield monkeys
end parse

private def parseEntries(
    filename: String,
    lines: Seq[String],
): Either[AocError, Seq[(MonkeyName, Job)]] = lines.zipWithIndex
  .foldLeft[Either[AocError, Seq[(MonkeyName, Job)]]](Right(Seq.empty)) {
    case (result, (line, index)) =>
      for
        entries <- result
        entry <- parseLine(filename, line.trim, index + 1)
        _ <- rejectDuplicate(filename, entries, entry._1, index + 1)
      yield entries :+ entry
  }
end parseEntries

private def rejectDuplicate(
    filename: String,
    entries: Seq[(MonkeyName, Job)],
    name: MonkeyName,
    lineNumber: Int,
): Either[AocError, Unit] =
  if entries.exists(_._1 == name) then
    Left(
      AocError.ParseError(filename, s"line $lineNumber: duplicate monkey name '${nameValue(name)}'")
    )
  else Right(())
end rejectDuplicate

private def parseLine(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, (MonkeyName, Job)] =
  if line.isEmpty then Left(AocError.ParseError(filename, s"line $lineNumber: blank line"))
  else
    line.split(":", 2) match
      case Array(rawName, rawJob) =>
        for
          name <- parseMonkeyName(filename, lineNumber, rawName.trim)
          job <- parseJob(filename, lineNumber, rawJob.trim)
        yield (name, job)
      case _ => Left(AocError.ParseError(filename, s"line $lineNumber: expected 'name: job'"))
end parseLine

private def parseJob(filename: String, lineNumber: Int, raw: String): Either[AocError, Job] =
  val tokens = raw.split("\\s+").toSeq.filter(_.nonEmpty)
  tokens match
    case Seq(number)                => parseNumber(filename, lineNumber, number).map(Job.Yell(_))
    case Seq(left, operator, right) =>
      for
        operation <- parseOperation(filename, lineNumber, operator)
        leftName <- parseMonkeyName(filename, lineNumber, left)
        rightName <- parseMonkeyName(filename, lineNumber, right)
      yield Job.Wait(operation, leftName, rightName)
    case _ => Left(AocError.ParseError(
        filename,
        s"line $lineNumber: expected 'number' or 'name op name', got '$raw'",
      ))
end parseJob

private def parseNumber(filename: String, lineNumber: Int, raw: String): Either[AocError, BigInt] =
  if raw.matches("-?[0-9]+") then Right(BigInt(raw))
  else Left(AocError.ParseError(filename, s"line $lineNumber: invalid number '$raw'"))

private def buildInput(filename: String, entries: Seq[(MonkeyName, Job)]): Either[AocError, Input] =
  val monkeys = entries.toMap
  for
    _ <- validateReferences(filename, entries, monkeys)
    _ <- validateAcyclic(filename, entries)
    _ <- Either.cond(
      monkeys.contains(rootName),
      (),
      AocError.ParseError(filename, "missing 'root' monkey job"),
    )
  yield Input(monkeys)
end buildInput

private def validateReferences(
    filename: String,
    entries: Seq[(MonkeyName, Job)],
    monkeys: Map[MonkeyName, Job],
): Either[AocError, Unit] =
  val unknown = entries.collectFirst {
    case (name, Job.Wait(_, left, _)) if !monkeys.contains(left)   => (name, left)
    case (name, Job.Wait(_, _, right)) if !monkeys.contains(right) => (name, right)
  }
  unknown match
    case Some((name, missing)) => Left(AocError.ParseError(
        filename,
        s"monkey ${nameValue(name)} references unknown monkey ${nameValue(missing)}",
      ))
    case None => Right(())
end validateReferences

private def validateAcyclic(
    filename: String,
    entries: Seq[(MonkeyName, Job)],
): Either[AocError, Unit] =
  val resolved = resolveAll(entries, yelledNames(entries))
  if resolved.size == entries.size then Right(())
  else
    val unresolved = entries.map(_._1).find(name => !resolved.contains(name))
    unresolved match
      case Some(name) =>
        Left(AocError.ParseError(filename, s"monkey ${nameValue(name)} depends on a cycle"))
      case None => Left(AocError.ParseError(filename, "monkey jobs contain a cycle"))
end validateAcyclic

/** Monkey names that yell immediately; a `Set` gives O(1) membership while resolving jobs. */
private def yelledNames(entries: Seq[(MonkeyName, Job)]): Set[MonkeyName] = entries
  .collect { case (name, Job.Yell(_)) => name }.toSet

/** Add waiting monkeys whose dependencies are resolved until reaching a fixpoint. */
@tailrec
private def resolveAll(
    entries: Seq[(MonkeyName, Job)],
    resolved: Set[MonkeyName],
): Set[MonkeyName] =
  val next = resolved ++ entries.collect {
    case (name, Job.Wait(_, left, right))
      if resolved.contains(left) && resolved.contains(right) && !resolved.contains(name) => name
  }
  if next.size == resolved.size then resolved else resolveAll(entries, next)
end resolveAll

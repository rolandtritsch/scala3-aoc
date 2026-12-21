package aoc2022.day11

import scala.annotation.tailrec

import aoc2022.util.AocError

/** The validated monkeys, ordered by their zero-based identifier. */
final case class Input(monkeys: Seq[Monkey])
end Input

/** Parse monkey sections separated by blank lines and validate every reference. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val blocks = splitBlocks(
    input.linesIterator.toSeq.map(_.trim).zipWithIndex.map((line, index) => (line, index + 1)).toSeq
  )
  if blocks.isEmpty then Left(AocError.ParseError(filename, "expected at least one monkey"))
  else
    for
      monkeys <- parseBlocks(filename, blocks)
      _ <- validateTargets(filename, monkeys)
      _ <- Either
        .cond(monkeys.size >= 2, (), AocError.ParseError(filename, "expected at least two monkeys"))
    yield Input(monkeys)
end parse

/** Split trimmed, line-numbered lines into non-empty blocks at blank-line boundaries. */
private def splitBlocks(lines: Seq[(String, Int)]): Seq[Seq[(String, Int)]] =
  @tailrec
  def loop(
      remaining: Seq[(String, Int)],
      current: Seq[(String, Int)],
      blocks: Seq[Seq[(String, Int)]],
  ): Seq[Seq[(String, Int)]] = remaining match
    case Seq() => if current.isEmpty then blocks.reverse else (current +: blocks).reverse
    case (line, number) +: rest =>
      if line.isEmpty then
        if current.isEmpty then loop(rest, Seq.empty, blocks)
        else loop(rest, Seq.empty, current +: blocks)
      else loop(rest, current :+ (line, number), blocks)
  end loop
  loop(lines, Seq.empty, Seq.empty)
end splitBlocks

private def parseBlocks(
    filename: String,
    blocks: Seq[Seq[(String, Int)]],
): Either[AocError, Seq[Monkey]] = blocks.zipWithIndex
  .foldLeft[Either[AocError, Seq[Monkey]]](Right(Seq.empty)) { case (result, (block, index)) =>
    for
      monkeys <- result
      monkey <- parseMonkey(filename, block, index)
    yield monkeys :+ monkey
  }
end parseBlocks

private def parseMonkey(
    filename: String,
    block: Seq[(String, Int)],
    index: Int,
): Either[AocError, Monkey] = block match
  case Seq(
      (header, headerNumber),
      (itemsLine, itemsNumber),
      (operationLine, operationNumber),
      (testLine, testNumber),
      (trueLine, trueNumber),
      (falseLine, falseNumber),
    ) =>
    for
      id <- parseHeader(filename, headerNumber, header, index)
      items <- parseItems(filename, itemsNumber, itemsLine)
      operation <- parseOperation(filename, operationNumber, operationLine)
      divisor <- parseDivisor(filename, testNumber, testLine)
      ifTrue <- parseTarget(filename, trueNumber, trueLine, "If true: throw to monkey ")
      ifFalse <- parseTarget(filename, falseNumber, falseLine, "If false: throw to monkey ")
    yield Monkey(id, items, operation, divisor, ifTrue, ifFalse)
  case _ =>
    val lineNumber = block.headOption.map(_._2).getOrElse(1)
    Left(AocError.ParseError(
      filename,
      s"line $lineNumber: expected a six-line monkey section, found ${block.size} lines",
    ))
end parseMonkey

private def parseHeader(
    filename: String,
    lineNumber: Int,
    line: String,
    expectedIndex: Int,
): Either[AocError, MonkeyId] =
  val prefix = "Monkey "
  if !line.startsWith(prefix) || !line.endsWith(":") then
    Left(AocError.ParseError(filename, s"line $lineNumber: expected 'Monkey N:'"))
  else
    val raw = line.substring(prefix.length, line.length - 1)
    parseNonNegativeInt(filename, lineNumber, raw, "monkey identifier").flatMap { value =>
      if value == expectedIndex then Right(MonkeyId(value))
      else
        Left(
          AocError
            .ParseError(filename, s"line $lineNumber: expected monkey $expectedIndex, found $value")
        )
    }
end parseHeader

private def parseItems(
    filename: String,
    lineNumber: Int,
    line: String,
): Either[AocError, Seq[BigInt]] =
  val prefix = "Starting items:"
  if !line.startsWith(prefix) then
    Left(AocError.ParseError(filename, s"line $lineNumber: expected 'Starting items:'"))
  else
    val rest = line.substring(prefix.length).trim
    if rest.isEmpty then Right(Seq.empty)
    else
      rest.split(",").toSeq.foldLeft[Either[AocError, Seq[BigInt]]](Right(Seq.empty)) {
        case (result, raw) =>
          for
            items <- result
            item <- parseBigInt(filename, lineNumber, raw.trim, "item worry level")
          yield items :+ item
      }
end parseItems

private def parseOperation(
    filename: String,
    lineNumber: Int,
    line: String,
): Either[AocError, Operation] =
  val prefix = "Operation: new = old "
  if !line.startsWith(prefix) then
    Left(AocError.ParseError(filename, s"line $lineNumber: expected 'Operation: new = old ...'"))
  else
    val tokens = line.substring(prefix.length).trim.split("\\s+").toSeq.filter(_.nonEmpty)
    tokens match
      case Seq("*", "old")  => Right(Operation.Square)
      case Seq("*", factor) => parseBigInt(filename, lineNumber, factor, "multiplication factor")
          .map(Operation.Multiply(_))
      case Seq("+", amount) => parseBigInt(filename, lineNumber, amount, "addition amount")
          .map(Operation.Add(_))
      case _ => Left(AocError.ParseError(
          filename,
          s"line $lineNumber: unsupported operation '${line.substring(prefix.length).trim}'",
        ))
end parseOperation

private def parseDivisor(
    filename: String,
    lineNumber: Int,
    line: String,
): Either[AocError, BigInt] =
  val prefix = "Test: divisible by "
  if !line.startsWith(prefix) then
    Left(AocError.ParseError(filename, s"line $lineNumber: expected 'Test: divisible by N'"))
  else
    parseBigInt(filename, lineNumber, line.substring(prefix.length).trim, "divisor")
      .flatMap { divisor =>
        Either.cond(
          divisor > 0,
          divisor,
          AocError.ParseError(filename, s"line $lineNumber: divisor must be positive"),
        )
      }
end parseDivisor

private def parseTarget(
    filename: String,
    lineNumber: Int,
    line: String,
    prefix: String,
): Either[AocError, MonkeyId] =
  if !line.startsWith(prefix) then
    Left(AocError.ParseError(filename, s"line $lineNumber: expected '$prefix N'"))
  else
    parseNonNegativeInt(filename, lineNumber, line.substring(prefix.length).trim, "target monkey")
      .map(MonkeyId(_))
end parseTarget

private def parseNonNegativeInt(
    filename: String,
    lineNumber: Int,
    raw: String,
    label: String,
): Either[AocError, Int] =
  if raw.matches("[0-9]+") then
    raw.toIntOption
      .toRight(AocError.ParseError(filename, s"line $lineNumber: $label out of range '$raw'"))
  else Left(AocError.ParseError(filename, s"line $lineNumber: invalid $label '$raw'"))
end parseNonNegativeInt

private def parseBigInt(
    filename: String,
    lineNumber: Int,
    raw: String,
    label: String,
): Either[AocError, BigInt] =
  if raw.matches("[0-9]+") then Right(BigInt(raw))
  else Left(AocError.ParseError(filename, s"line $lineNumber: invalid $label '$raw'"))
end parseBigInt

private def validateTargets(filename: String, monkeys: Seq[Monkey]): Either[AocError, Unit] =
  val validIds = monkeys.map(_.id).toSet
  monkeys.collectFirst {
    case monkey if !validIds.contains(monkey.ifTrue)  => (monkey.id, monkey.ifTrue)
    case monkey if !validIds.contains(monkey.ifFalse) => (monkey.id, monkey.ifFalse)
  } match
    case Some((from, missing)) => Left(
        AocError
          .ParseError(filename, s"monkey ${from.value} throws to unknown monkey ${missing.value}")
      )
    case None => Right(())
end validateTargets

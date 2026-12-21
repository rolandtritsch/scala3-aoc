package aoc2022.day13

import scala.annotation.tailrec

import aoc2022.util.AocError

/** The validated list of packet pairs from the distress signal. */
final case class Input(pairs: Seq[PacketPair])
end Input

/** Parse blank-line-separated blocks, each holding a left and a right packet line. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val numbered = input.linesIterator.toSeq.map(_.trim).zipWithIndex
    .map((line, index) => (line, index + 1)).toSeq
  val blocks = splitBlocks(numbered)
  if blocks.isEmpty then
    Left(AocError.ParseError(filename, "expected at least one pair of packets"))
  else
    for
      _ <- validateBlockSizes(filename, blocks)
      pairs <- parseBlocks(filename, blocks)
    yield Input(pairs)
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

/** Require exactly one left and one right packet line in every block. */
private def validateBlockSizes(
    filename: String,
    blocks: Seq[Seq[(String, Int)]],
): Either[AocError, Unit] = blocks.zipWithIndex.collectFirst {
  case (block, index) if block.length != 2 =>
    val lineNumber = block.headOption.map(_._2).getOrElse(1)
    AocError.ParseError(
      filename,
      s"line $lineNumber: pair ${index + 1} must hold two packets, found ${block.length} lines",
    )
}.toLeft(())
end validateBlockSizes

/** Parse every block into a pair, keeping the input's pair order. */
private def parseBlocks(
    filename: String,
    blocks: Seq[Seq[(String, Int)]],
): Either[AocError, Seq[PacketPair]] = blocks.zipWithIndex
  .foldLeft[Either[AocError, Seq[PacketPair]]](Right(Seq.empty)) { case (result, (block, index)) =>
    for
      pairs <- result
      pair <- parsePair(filename, block, index)
    yield pairs :+ pair
  }
end parseBlocks

private def parsePair(
    filename: String,
    block: Seq[(String, Int)],
    index: Int,
): Either[AocError, PacketPair] = block match
  case Seq((leftLine, leftNumber), (rightLine, rightNumber)) =>
    for
      left <- parsePacketLine(filename, leftNumber, leftLine)
      right <- parsePacketLine(filename, rightNumber, rightLine)
    yield PacketPair(left, right)
  case _ => Left(AocError.ParseError(filename, s"pair ${index + 1}: expected two packet lines"))
end parsePair

/** Parse one packet line; the packet itself must be a list, with nothing trailing it. */
private def parsePacketLine(
    filename: String,
    lineNumber: Int,
    line: String,
): Either[AocError, Packet] = parseValue(filename, line, 0).left.map(withLine(lineNumber))
  .flatMap((value, next) => packetFrom(filename, lineNumber, line, next, value))
end parsePacketLine

/** Reject trailing characters, then require the parsed value to be a list. */
private def packetFrom(
    filename: String,
    lineNumber: Int,
    line: String,
    next: Int,
    value: PacketValue,
): Either[AocError, Packet] =
  val end = skipSpaces(line, next)
  if end < line.length then
    Left(
      AocError
        .ParseError(filename, s"line $lineNumber, character ${end + 1}: unexpected trailing input")
    )
  else
    value match
      case PacketValue.Nested(items)   => Right(Packet(items))
      case PacketValue.Integer(number) => Left(AocError.ParseError(
          filename,
          s"line $lineNumber: expected a packet list, found integer $number",
        ))
end packetFrom

/** Prefix a character-position parse failure with the line it came from. */
private def withLine(lineNumber: Int)(error: AocError): AocError = error match
  case AocError.ParseError(filename, message) => AocError
      .ParseError(filename, s"line $lineNumber, $message")
  case x @ AocError.FileReadError(_, _) => x
  case x @ AocError.ValidationError(_)  => x

/** Whitespace carries no meaning inside a packet, so skip it before each token. */
private def skipSpaces(text: String, start: Int): Int =
  val found = text.indexWhere(!_.isWhitespace, start)
  if found < 0 then text.length else found

/** Parse one value at or after `start`, returning it and the next unread position. */
private def parseValue(
    filename: String,
    text: String,
    start: Int,
): Either[AocError, (PacketValue, Int)] = skipSpaces(text, start) match
  case position if position >= text.length =>
    Left(AocError.ParseError(filename, s"character ${position + 1}: expected a value"))
  case position if text(position) == '[' => parseList(filename, text, position + 1)
  case position                          => parseInteger(filename, text, position)
end parseValue

/** Parse a non-negative integer: a non-empty run of digits. */
private def parseInteger(
    filename: String,
    text: String,
    start: Int,
): Either[AocError, (PacketValue, Int)] =
  val digits = text.drop(start).takeWhile(_.isDigit)
  if digits.isEmpty then
    Left(AocError.ParseError(filename, s"character ${start + 1}: expected an integer or '['"))
  else
    digits.toIntOption match
      case Some(number) => Right((PacketValue.Integer(number), start + digits.length))
      case None         => Left(
          AocError.ParseError(filename, s"character ${start + 1}: integer '$digits' is too large")
        )
end parseInteger

/** Parse a list after its opening bracket, up to and including the closing bracket. */
private def parseList(
    filename: String,
    text: String,
    start: Int,
): Either[AocError, (PacketValue, Int)] = skipSpaces(text, start) match
  case position if position >= text.length =>
    Left(AocError.ParseError(filename, s"character ${position + 1}: unclosed '['"))
  case position if text(position) == ']' => Right((PacketValue.Nested(Seq.empty), position + 1))
  case position                          => parseItems(filename, text, position, Seq.empty)
end parseList

/** Accumulate comma-separated list items, newest first, until the closing bracket.
  *
  * Recursion depth is bounded by the number of items in one list, not by the whole input.
  */
private def parseItems(
    filename: String,
    text: String,
    position: Int,
    items: Seq[PacketValue],
): Either[AocError, (PacketValue, Int)] = parseValue(filename, text, position)
  .flatMap((value, next) => itemSeparator(filename, text, next, value, items))
end parseItems

/** Consume the separator after one list item: either a comma or the closing bracket. */
private def itemSeparator(
    filename: String,
    text: String,
    next: Int,
    value: PacketValue,
    items: Seq[PacketValue],
): Either[AocError, (PacketValue, Int)] = skipSpaces(text, next) match
  case after if after >= text.length =>
    Left(AocError.ParseError(filename, s"character ${after + 1}: unclosed '['"))
  case after if text(after) == ',' =>
    parseItems(filename, text, skipSpaces(text, after + 1), value +: items)
  case after if text(after) == ']' =>
    Right((PacketValue.Nested((value +: items).reverse), after + 1))
  case after => Left(AocError.ParseError(filename, s"character ${after + 1}: expected ',' or ']'"))
end itemSeparator

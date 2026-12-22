package aoc2024.day25

import aoc2024.util.AocError

/** The locks and keys recovered for the floor. */
final case class Schematics(locks: Seq[Schematic.Lock], keys: Seq[Schematic.Key])

/** Parse blank-line-separated 7x5 schematics into validated locks and keys. */
def parse(filename: String, input: String): Either[AocError, Schematics] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty || lines.forall(_.isEmpty) then
    Left(AocError.ParseError(filename, "expected at least one schematic"))
  else splitBlocks(filename, lines, 1).flatMap(parseBlocks(filename, _))

/** Split raw lines into 7-row schematic blocks, requiring a blank line between blocks. */
private def splitBlocks(
    filename: String,
    lines: Seq[String],
    firstLineNumber: Int,
): Either[AocError, Seq[(Seq[String], Int)]] =
  if lines.isEmpty then Right(Seq.empty)
  else
    val (block, rest) = lines.splitAt(7)
    block.indexWhere(_.isEmpty) match
      case index if index >= 0 =>
        Left(
          AocError.ParseError(filename, s"line ${firstLineNumber + index}: unexpected blank line")
        )
      case _ if block.length < 7 =>
        Left(AocError.ParseError(
          filename,
          s"line ${firstLineNumber + block.length}: expected 7 schematic rows, found ${block
              .length}",
        ))
      case _ if rest.isEmpty       => Right(Seq((block, firstLineNumber)))
      case _ if rest.head.nonEmpty =>
        Left(AocError.ParseError(
          filename,
          s"line ${firstLineNumber + 7}: expected a blank line between schematics",
        ))
      case _ => splitBlocks(filename, rest.tail, firstLineNumber + 8)
          .map((block, firstLineNumber) +: _)
end splitBlocks

/** Parse every schematic block, keeping locks and keys in input order. */
private def parseBlocks(
    filename: String,
    blocks: Seq[(Seq[String], Int)],
): Either[AocError, Schematics] = blocks
  .foldLeft[Either[AocError, (Seq[Schematic.Lock], Seq[Schematic.Key])]](Right(
    (Seq.empty, Seq.empty)
  )) { case (acc, (rows, firstLineNumber)) =>
    acc.flatMap { (locks, keys) =>
      parseBlock(filename, rows, firstLineNumber).map {
        case lock @ Schematic.Lock(_) => (locks :+ lock, keys)
        case key @ Schematic.Key(_)   => (locks, keys :+ key)
      }
    }
  }.map((locks, keys) => Schematics(locks, keys))
end parseBlocks

/** Validate a 7-row block and classify it as a lock or key with five column heights. */
private def parseBlock(
    filename: String,
    rows: Seq[String],
    firstLineNumber: Int,
): Either[AocError, Schematic] = rows.zipWithIndex
  .foldLeft[Either[AocError, Unit]](Right(())) { case (acc, (row, index)) =>
    acc.flatMap(_ => validateRow(filename, firstLineNumber + index, row))
  }.flatMap(_ => classifyBlock(filename, rows, firstLineNumber))
end parseBlock

/** Require a schematic row to be exactly five characters drawn from `#` and `.`. */
private def validateRow(filename: String, lineNumber: Int, row: String): Either[AocError, Unit] =
  if row.length != 5 then
    Left(
      AocError.ParseError(filename, s"line $lineNumber: row width ${row.length} does not match 5")
    )
  else
    row.indexWhere(char => char != '#' && char != '.') match
      case column if column >= 0 =>
        Left(AocError.ParseError(
          filename,
          s"line $lineNumber: invalid schematic character '${row
              .charAt(column)}' at column ${column + 1}",
        ))
      case _ => Right(())
end validateRow

/** Classify a validated 7x5 block and compute heights from its five interior rows. */
private def classifyBlock(
    filename: String,
    rows: Seq[String],
    firstLineNumber: Int,
): Either[AocError, Schematic] = rows match
  case Seq(top, first, second, third, fourth, fifth, bottom) =>
    val interior = Seq(first, second, third, fourth, fifth)
    val heights = (0 until 5).map(column => interior.count(_.charAt(column) == '#'))
    if top.forall(_ == '#') && bottom.forall(_ == '.') then Right(Schematic.Lock(heights))
    else if top.forall(_ == '.') && bottom.forall(_ == '#') then Right(Schematic.Key(heights))
    else
      Left(AocError.ParseError(
        filename,
        s"line $firstLineNumber: expected a lock (top filled, bottom empty) or a key (top empty, bottom filled)",
      ))
  case _ =>
    Left(AocError.ParseError(filename, s"line $firstLineNumber: expected a schematic with 7 rows"))
end classifyBlock

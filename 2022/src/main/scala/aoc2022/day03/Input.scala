package aoc2022.day03

import aoc2022.util.AocError

/** The validated list of rucksacks, plus groups of three sharing one badge. */
final case class Input(rucksacks: Seq[Rucksack], groups: Seq[RucksackGroup])
end Input

/** Parse one rucksack per line, validating equal compartments and one shared item type. */
def parse(filename: String, input: String): Either[AocError, Input] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one rucksack"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Rucksack]]](Right(Seq.empty)) {
      case (result, (line, index)) =>
        for
          rucksacks <- result
          rucksack <- parseRucksack(filename, line.trim, index + 1)
        yield rucksacks :+ rucksack
    }.flatMap(rucksacks => parseGroups(filename, rucksacks).map(groups => Input(rucksacks, groups)))
end parse

private def parseRucksack(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, Rucksack] =
  if line.isEmpty || line.length % 2 != 0 then
    Left(
      AocError.ParseError(filename, s"line $lineNumber: expected an even number of items: '$line'")
    )
  else
    val items = line.zipWithIndex
      .foldLeft[Either[AocError, Seq[Item]]](Right(Seq.empty)) { case (result, (char, position)) =>
        for
          parsed <- result
          item <- parseItem(filename, lineNumber, position, char)
        yield parsed :+ item
      }
    items.flatMap { parsed =>
      val (first, second) = parsed.splitAt(line.length / 2)
      val rucksack = Rucksack(first, second)
      val shared = sharedItems(rucksack)
      if shared.size == 1 then Right(rucksack)
      else
        Left(AocError.ParseError(
          filename,
          s"line $lineNumber: expected exactly one shared item type, found ${shared.size}",
        ))
    }
end parseRucksack

private def parseGroups(
    filename: String,
    rucksacks: Seq[Rucksack],
): Either[AocError, Seq[RucksackGroup]] =
  if rucksacks.size % 3 != 0 then
    Left(
      AocError
        .ParseError(filename, s"expected rucksacks in groups of three, found ${rucksacks.size}")
    )
  else
    rucksacks.grouped(3).toSeq.foldLeft[Either[AocError, Seq[RucksackGroup]]](Right(Seq.empty)) {
      (result, chunk) =>
        chunk match
          case Seq(first, second, third) =>
            val group = RucksackGroup(first, second, third)
            val shared = sharedAmongGroup(group)
            if shared.size == 1 then result.map(_ :+ group)
            else
              Left(AocError.ParseError(
                filename,
                s"expected exactly one shared badge per group, found ${shared.size}",
              ))
          case _ => Left(AocError.ParseError(filename, "expected groups of three rucksacks"))
    }
end parseGroups

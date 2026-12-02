package aoc2018.day03

import aoc2018.util.AocError

/** A single claim: `#id @ left,top: widthxheight`, in inches from the fabric's top-left corner. */
final case class Claim(id: Int, left: Int, top: Int, width: Int, height: Int)

/** Parse the whole claim list, preserving line order, and reject a file with no claims. */
def parse(filename: String, input: String): Either[AocError, Seq[Claim]] = input.linesIterator
  .zipWithIndex
  .foldLeft[Either[AocError, Seq[Claim]]](Right(Seq.empty)) { case (result, (line, index)) =>
    for
      claims <- result
      claim <- parseClaim(filename, line, index + 1)
    yield claim +: claims
  }.flatMap { reversed =>
    if reversed.isEmpty then Left(AocError.ParseError(filename, "expected at least one claim"))
    else Right(reversed.reverse)
  }
end parse

private val claimPattern = """^#(\d+) @ (\d+),(\d+): (\d+)x(\d+)$""".r

/** Parse one `#id @ left,top: widthxheight` line into a validated [[Claim]]. */
def parseClaim(filename: String, line: String, lineNumber: Int): Either[AocError, Claim] =
  line match
    case claimPattern(id, left, top, width, height) =>
      for
        idValue <- natural(filename, "id", id, lineNumber)
        leftValue <- natural(filename, "left", left, lineNumber)
        topValue <- natural(filename, "top", top, lineNumber)
        widthValue <- positive(filename, "width", width, lineNumber)
        heightValue <- positive(filename, "height", height, lineNumber)
      yield Claim(idValue, leftValue, topValue, widthValue, heightValue)
    case _ => Left(
        AocError
          .ParseError(filename, s"line $lineNumber: expected '#id @ left,top: widthxheight': $line")
      )
end parseClaim

private def natural(
    filename: String,
    field: String,
    raw: String,
    lineNumber: Int,
): Either[AocError, Int] = raw.toIntOption.filter(_ >= 0).toRight(
  AocError.ParseError(filename, s"line $lineNumber: $field must be a non-negative integer: $raw")
)
end natural

private def positive(
    filename: String,
    field: String,
    raw: String,
    lineNumber: Int,
): Either[AocError, Int] = raw.toIntOption.filter(_ > 0).toRight(
  AocError.ParseError(filename, s"line $lineNumber: $field must be a positive integer: $raw")
)
end positive

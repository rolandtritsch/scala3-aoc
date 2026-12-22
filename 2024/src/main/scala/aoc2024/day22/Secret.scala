package aoc2024.day22

import aoc2024.util.AocError

/** A buyer's pseudorandom secret number, kept as a 24-bit value in `[0, PruneModulus)`. */
opaque type Secret = Long

/** The modulus the puzzle prunes secret numbers by (`2^24`). */
val PruneModulus: Long = 16777216L

/** Expose the underlying numeric value of a secret number. */
def secretValue(secret: Secret): Long = secret

/** Parse a buyer's initial secret numbers, one non-negative 24-bit integer per line. */
def parse(filename: String, input: String): Either[AocError, Seq[Secret]] =
  val lines = input.linesIterator.toSeq
  if lines.isEmpty then Left(AocError.ParseError(filename, "expected at least one secret number"))
  else
    lines.zipWithIndex.foldLeft[Either[AocError, Seq[Secret]]](Right(Vector.empty)) {
      case (acc, (line, index)) => acc
          .flatMap(secrets => parseLine(filename, index + 1, line).map(secrets :+ _))
    }
end parse

/** Parse one line as a secret number, rejecting blanks, whitespace, and out-of-range values. */
private def parseLine(filename: String, lineNumber: Int, line: String): Either[AocError, Secret] =
  if line.isEmpty then Left(AocError.ParseError(filename, s"line $lineNumber: empty line"))
  else if line.exists(_.isWhitespace) then
    Left(AocError.ParseError(
      filename,
      s"line $lineNumber: unexpected whitespace at column ${line.indexWhere(_.isWhitespace) + 1}",
    ))
  else if !line.forall(_.isDigit) then
    Left(AocError.ParseError(filename, s"line $lineNumber: expected a non-negative integer"))
  else
    line.toLongOption.filter(value => value >= 0 && value < PruneModulus)
      .toRight(AocError.ParseError(
        filename,
        s"line $lineNumber: secret number must be in [0, $PruneModulus): $line",
      ))
end parseLine

/** Mix a shifted value into the secret and prune it back to 24 bits. */
private def mixAndPrune(secret: Secret, shifted: Long): Secret = (secret ^ shifted) % PruneModulus

/** Produce the next secret number in a buyer's sequence. */
def nextSecret(secret: Secret): Secret =
  val first = mixAndPrune(secret, secret * 64L)
  val second = mixAndPrune(first, first / 32L)
  mixAndPrune(second, second * 2048L)

/** Advance a secret number the given number of steps through the pseudorandom sequence. */
def advance(secret: Secret, steps: Int): Secret = (1 to steps)
  .foldLeft(secret)((current, _) => nextSecret(current))

package aoc2020.day05

import aoc2020.util.AocError

/** A seat row in 0..127, derived from seven F/B partition steps. */
opaque type Row = Int

/** A seat column in 0..7, derived from three L/R partition steps. */
opaque type Column = Int

/** A seat identifier: row * 8 + column. */
opaque type SeatId = Int

final case class BoardingPass(row: Row, column: Column)

private[day05] def rowValue(row: Row): Int = row

private[day05] def columnValue(column: Column): Int = column

private[day05] def seatIdValue(seatId: SeatId): Int = seatId

/** Seat identifier for a boarding pass, as row * 8 + column. */
def seatId(pass: BoardingPass): SeatId = rowValue(pass.row) * 8 + columnValue(pass.column)

/** Decode a partition string where `lower` selects bit 0 and `upper` selects bit 1. */
private[day05] def decodePartition(
    filename: String,
    lineNumber: Int,
    symbols: String,
    lower: Char,
    upper: Char,
): Either[AocError, Int] = symbols.foldLeft[Either[AocError, Int]](Right(0)) { (result, symbol) =>
  for
    value <- result
    bit <-
      if symbol == upper then Right(1)
      else if symbol == lower then Right(0)
      else
        Left(AocError.ParseError(
          filename,
          s"line $lineNumber: unexpected partition character '$symbol' in \"$symbols\"",
        ))
  yield value * 2 + bit
}
end decodePartition

/** Parse one ten-character boarding pass: seven row steps followed by three column steps. */
def parseBoardingPass(
    filename: String,
    line: String,
    lineNumber: Int,
): Either[AocError, BoardingPass] =
  if line.length != 10 then
    Left(
      AocError.ParseError(filename, s"line $lineNumber: expected 10 characters, got ${line.length}")
    )
  else
    for
      row <- decodePartition(filename, lineNumber, line.substring(0, 7), 'F', 'B')
      column <- decodePartition(filename, lineNumber, line.substring(7, 10), 'L', 'R')
    yield BoardingPass(row, column)
end parseBoardingPass

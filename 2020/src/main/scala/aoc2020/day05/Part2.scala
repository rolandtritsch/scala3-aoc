package aoc2020.day05

/** The unique missing seat strictly between two present adjacent-ID seats, if any.
  *
  * Missing seats at the very front and back of the plane have no present neighbor on one side and
  * are therefore ignored.
  */
def part2(input: Input): Option[Int] =
  val ids = input.passes.map(pass => seatIdValue(seatId(pass))).sorted
  ids.zip(ids.drop(1)).collectFirst { case (lower, upper) if upper - lower == 2 => lower + 1 }

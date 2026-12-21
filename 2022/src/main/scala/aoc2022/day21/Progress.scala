package aoc2022.day21

import aoc2022.util.AocError

/** Outcome of one dependency-resolution pass. */
private enum Progress:
  case Continue(values: Map[MonkeyName, BigInt])
  case Failed(error: AocError)
end Progress

package aoc2018.day15

/** The result of processing one combat round: either every living fighter acted, or combat ended.
  */
private enum Round:
  case Completed(cave: Cave)
  case Ended(cave: Cave)

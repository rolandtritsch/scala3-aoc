package aoc2018.day18

/** The state of a single acre in the lumber collection area: open ground (`.`), trees (`|`), or a
  * lumberyard (`#`).
  */
enum Cell:
  case Open, Trees, Lumberyard

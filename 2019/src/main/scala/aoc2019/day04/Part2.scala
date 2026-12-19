package aoc2019.day04

/** Check whether a six-digit number meets the extended password criteria:
  *   - two adjacent digits are the same (and not part of a larger group)
  *   - digits never decrease from left to right
  */
def isValidPasswordPart2(n: Int): Boolean =
  val s = n.toString
  s.length == 6 && s.sliding(2).forall(pair => pair(0) <= pair(1)) && hasExactlyTwoGroup(s)

/** Check if there is a group of exactly two identical consecutive digits. */
private def hasExactlyTwoGroup(s: String): Boolean =
  val runs = s.foldLeft(List.empty[(Char, Int)]) { case (acc, c) =>
    acc match
      case (char, n) :: rest if char == c => (char, n + 1) :: rest
      case _                              => (c, 1) :: acc
  }.reverse
  runs.exists(_._2 == 2)
end hasExactlyTwoGroup

/** Count the valid passwords within the given range (inclusive). */
def part2(range: PasswordRange): Int = (range.low to range.high).count(isValidPasswordPart2)

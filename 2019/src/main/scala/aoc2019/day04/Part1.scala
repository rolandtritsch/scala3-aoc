package aoc2019.day04

/** Check whether a six-digit number meets the password criteria:
  *   - two adjacent digits are the same
  *   - digits never decrease from left to right
  */
def isValidPassword(n: Int): Boolean =
  val s = n.toString
  s.length == 6 && s.sliding(2).exists(pair => pair(0) == pair(1)) && s.sliding(2)
    .forall(pair => pair(0) <= pair(1))

/** Count the valid passwords within the given range (inclusive). */
def part1(range: PasswordRange): Int = (range.low to range.high).count(isValidPassword)

package aoc2020.day02

/** Count passwords valid under part 1: the policy letter occurs within the inclusive range. */
def part1(input: Input): Int = input.entries.count(isValid)

private def isValid(entry: PasswordEntry): Boolean =
  val (minimum, maximum) = countRangeBounds(entry.policy.range)
  val occurrences = entry.password.count(symbol => symbol == letterValue(entry.policy.letter))
  occurrences >= minimum && occurrences <= maximum

package aoc2020.day02

/** Count passwords valid under part 2: exactly one policy position contains the letter. */
def part2(input: Input): Int = input.entries.count(isValidPositionEntry)

private def isValidPositionEntry(entry: PasswordEntry): Boolean =
  val (first, second) = countRangeBounds(entry.policy.range)
  val target = letterValue(entry.policy.letter)
  matchesAt(entry.password, first, target) != matchesAt(entry.password, second, target)

private def matchesAt(password: String, position: Int, target: Char): Boolean = position >= 1 &&
  position <= password.length && password.charAt(position - 1) == target

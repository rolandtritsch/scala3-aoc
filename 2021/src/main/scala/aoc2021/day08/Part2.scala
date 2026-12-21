package aoc2021.day08

import aoc2021.util.AocError

/** Patterns having the given number of lit wires. */
private def patternsOfSize(patterns: Seq[Pattern], size: Int): Seq[Pattern] = patterns
  .filter(candidate => patternSize(candidate) == size)

/** The sole pattern having `size` wires, if exactly one exists. */
private def uniquePattern(patterns: Seq[Pattern], size: Int): Option[Pattern] = PartialFunction
  .condOpt(patternsOfSize(patterns, size)):
    case Seq(only) => only

/** Map every signal pattern to its digit using segment counts and subset relations.
  *
  * Canonical digits: 1 has 2 segments, 7 has 3, 4 has 4, 8 has 7. Among the 5-segment digits, only
  * 3 contains all of 1; among the 6-segment digits, 6 is the one missing part of 1, 9 contains 3,
  * and 0 is the remaining one; 5 is the 5-segment pattern inside 6, and 2 is the remaining
  * 5-segment pattern.
  */
private def decodeTable(patterns: Seq[Pattern]): Option[Map[Pattern, Int]] =
  val fives = patternsOfSize(patterns, 5)
  val sixes = patternsOfSize(patterns, 6)
  for
    one <- uniquePattern(patterns, 2)
    seven <- uniquePattern(patterns, 3)
    four <- uniquePattern(patterns, 4)
    eight <- uniquePattern(patterns, 7)
    three <- fives.find(candidate => patternIncludes(candidate, one))
    six <- sixes.find(candidate => !patternIncludes(candidate, one))
    nine <- sixes.find(candidate => patternIncludes(candidate, three))
    zero <- sixes.find(candidate => candidate != six && candidate != nine)
    five <- fives.find(candidate => candidate != three && patternIncludes(six, candidate))
    two <- fives.find(candidate => candidate != three && candidate != five)
  yield Map(
    zero -> 0,
    one -> 1,
    two -> 2,
    three -> 3,
    four -> 4,
    five -> 5,
    six -> 6,
    seven -> 7,
    eight -> 8,
    nine -> 9,
  )
end decodeTable

/** Decode four output patterns into their four-digit number. */
private def outputValue(table: Map[Pattern, Int], output: Seq[Pattern]): Option[Int] = output
  .foldLeft[Option[Int]](Some(0)) { (accumulated, pattern) =>
    for
      value <- accumulated
      digit <- table.get(pattern)
    yield value * 10 + digit
  }
end outputValue

/** The decoded output of one display entry. */
private def entryValue(entry: Entry): Option[Int] = decodeTable(entry.patterns)
  .flatMap(table => outputValue(table, entry.output))

/** Sum of every entry's decoded four-digit output. */
def part2(input: Input): Either[AocError, Int] = input.entries
  .foldLeft[Either[AocError, Int]](Right(0)) { (total, entry) =>
    for
      sum <- total
      value <- entryValue(entry)
        .toRight(AocError.ValidationError("Day08 part2: could not deduce a complete digit mapping"))
    yield sum + value
  }
end part2

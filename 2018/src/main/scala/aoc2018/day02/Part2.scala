package aoc2018.day02

def part2(input: Input): String = input.ids.combinations(2)
  .collectFirst { case Seq(a, b) if differInOnePosition(a, b) => commonLetters(a, b) }.getOrElse("")

/** True when two box IDs differ at exactly one position and are otherwise identical. */
private def differInOnePosition(a: BoxId, b: BoxId): Boolean = a.value.zip(b.value)
  .count((x, y) => x != y) == 1

/** The letters shared by two box IDs, with the single differing letter removed. */
private def commonLetters(a: BoxId, b: BoxId): String = a.value.zip(b.value)
  .collect { case (x, y) if x == y => x }.mkString

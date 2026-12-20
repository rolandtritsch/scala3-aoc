package aoc2020.day06

/** Sum, over every group, of the number of questions everyone answered yes to. */
def part2(input: Input): Int = input.groups.map(commonQuestions).map(_.size).sum

private def commonQuestions(group: Group): Set[Question] = group.people.map(_.questions)
  .reduceLeftOption(_ intersect _).getOrElse(Set.empty)

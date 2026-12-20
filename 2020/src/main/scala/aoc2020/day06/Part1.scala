package aoc2020.day06

/** Sum, over every group, of the number of distinct questions anyone answered yes to. */
def part1(input: Input): Int = input.groups.map(groupQuestions).map(_.size).sum

private def groupQuestions(group: Group): Set[Question] = group.people.flatMap(_.questions).toSet

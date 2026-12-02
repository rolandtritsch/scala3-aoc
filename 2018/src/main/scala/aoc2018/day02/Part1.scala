package aoc2018.day02

def part1(input: Input): Int =
  val withExactlyTwo = input.ids.count(hasLetterCount(_, 2))
  val withExactlyThree = input.ids.count(hasLetterCount(_, 3))
  withExactlyTwo * withExactlyThree

private def hasLetterCount(id: BoxId, target: Int): Boolean = id.value.groupBy(identity).values
  .exists(_.size == target)

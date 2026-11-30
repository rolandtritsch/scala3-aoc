package aoc2017.day07

def part1(input: Input): String =
  val allNames = input.programs.map(_.name).toSet
  val allChildren = input.programs.flatMap(_.children).toSet
  val bottomPrograms = allNames -- allChildren
  bottomPrograms.head

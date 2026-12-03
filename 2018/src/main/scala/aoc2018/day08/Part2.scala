package aoc2018.day08

/** Value of the license-file root node under the Day08 part-two rules. */
def part2(node: Node): Int =
  if node.children.isEmpty then node.metadata.sum
  else node.metadata.flatMap(index => node.children.lift(index - 1)).map(part2).sum

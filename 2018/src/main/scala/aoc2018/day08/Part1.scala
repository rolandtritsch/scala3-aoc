package aoc2018.day08

/** Sum of every metadata entry across the license-file tree. */
def part1(node: Node): Int = node.metadata.sum + node.children.map(part1).sum

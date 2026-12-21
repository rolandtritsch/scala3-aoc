package aoc2021.day09

/** Sum the risk levels (height plus one) of every low point in the heightmap. */
def part1(input: Input): Int =
  val map = input.heightmap
  lowPoints(map).flatMap(position => heightAt(map, position).map(h => heightValue(h) + 1)).sum

package aoc2023.day06

/** Product of the winning hold-time counts for every race. */
def part1(races: Seq[Race]): Long = races.map(waysToBeat).product

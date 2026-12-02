package aoc2018.day01

/** @return the resulting frequency after applying every change, starting from zero. */
def part1(input: Input): Int = input.changes.map(changeValue).sum

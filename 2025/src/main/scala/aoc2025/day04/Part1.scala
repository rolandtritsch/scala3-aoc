package aoc2025.day04

/** Count rolls of paper a forklift can reach in the initial diagram. */
def part1(diagram: Diagram): Long = accessibleRolls(diagram).size.toLong

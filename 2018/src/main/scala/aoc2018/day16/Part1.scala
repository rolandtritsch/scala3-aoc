package aoc2018.day16

/** @return how many samples behave like three or more of the sixteen opcodes. */
def part1(input: Input): Int = input.samples.count(sample => matchingOpcodes(sample).size >= 3)

package aoc2020.day04

/** Count passports that contain every required field with a valid value. */
def part2(input: Input): Int = input.passports.count(isValidPassport)

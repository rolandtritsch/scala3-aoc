package aoc2020.day04

/** Count passports that contain every required field (cid optional). */
def part1(input: Input): Int = input.passports
  .count(passport => requiredFields.forall(passport.fields.contains))

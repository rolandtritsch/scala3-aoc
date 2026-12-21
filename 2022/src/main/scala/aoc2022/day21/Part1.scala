package aoc2022.day21

import aoc2022.util.AocError

/** Evaluate the monkey jobs and return the number yelled by `root`. */
def part1(input: Input): Either[AocError, BigInt] = evaluateAll(input.monkeys).flatMap { values =>
  values.get(rootName).toRight(AocError.ValidationError("missing root monkey value"))
}

package aoc2019.day02

/** Find the noun (address 1) and verb (address 2) that produce the target output 19690720, then
  * return 100 * noun + verb.
  */
def part2(input: Input): Int =
  val target = 19690720
  val initial = input.program

  val results =
    for
      noun <- (0 to 99).iterator
      verb <- (0 to 99).iterator
      patched = initial.updated(1, noun).updated(2, verb)
      output = execute(patched)(0) if output == target
    yield 100 * noun + verb

  results.next()
end part2

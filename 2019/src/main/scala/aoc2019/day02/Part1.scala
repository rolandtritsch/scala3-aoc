package aoc2019.day02

/** Restore the gravity assist program to the "1202 program alarm" state, run it, and return the
  * value left at position 0.
  */
def part1(input: Input): Int =
  val patched = input.program.updated(1, 12).updated(2, 2)
  val finalMemory = execute(patched)
  finalMemory(0)

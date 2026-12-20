package aoc2019.day13

/** Run the Intcode arcade program and count the number of block tiles (tile id 2) on the screen
  * when the game exits.
  */
def part1(input: Input): Int =
  val (_, outputs) = runToCompletion(VMState.initial(input.program), Seq.empty)
  outputs.grouped(3).count: triple =>
    triple.size == 3 && triple(2) == 2L

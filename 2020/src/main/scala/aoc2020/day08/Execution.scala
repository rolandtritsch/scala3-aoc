package aoc2020.day08

/** Run the program until an instruction repeats (`Looped`) or execution leaves the program
  * (`Terminated`), carrying the accumulator at that moment.
  */
def run(instructions: Seq[Instruction]): Outcome =
  @scala.annotation.tailrec
  def loop(position: Int, accumulator: Int, visited: Set[Int]): Outcome =
    if position < 0 || position >= instructions.length then Outcome.Terminated(accumulator)
    else if visited.contains(position) then Outcome.Looped(accumulator)
    else
      val instruction = instructions(position)
      val nextVisited = visited + position
      instruction.operation match
        case Operation.Acc => loop(position + 1, accumulator + instruction.argument, nextVisited)
        case Operation.Jmp => loop(position + instruction.argument, accumulator, nextVisited)
        case Operation.Nop => loop(position + 1, accumulator, nextVisited)
  end loop
  loop(0, 0, Set.empty)
end run

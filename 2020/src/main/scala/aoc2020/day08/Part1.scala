package aoc2020.day08

/** Run the boot code until an instruction repeats or execution leaves the program. */
def part1(input: Input): Int =
  @scala.annotation.tailrec
  def loop(position: Int, accumulator: Int, visited: Set[Int]): Int =
    if position < 0 || position >= input.instructions.length || visited.contains(position) then
      accumulator
    else
      val instruction = input.instructions(position)
      val nextVisited = visited + position
      instruction.operation match
        case Operation.Acc => loop(position + 1, accumulator + instruction.argument, nextVisited)
        case Operation.Jmp => loop(position + instruction.argument, accumulator, nextVisited)
        case Operation.Nop => loop(position + 1, accumulator, nextVisited)
  end loop
  loop(0, 0, Set.empty)
end part1

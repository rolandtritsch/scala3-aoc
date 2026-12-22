package aoc2024.day03

/** Sum of the enabled `mul` results; `mul` instructions run until a `don't()` turns them off. */
def part2(memory: Memory): Int =
  val (_, total) = memory.instructions.foldLeft((Enabled.On, 0))(step)
  total

/** Apply one instruction to the running (enabled, sum) state. */
private def step(acc: (Enabled, Int), instruction: Instruction): (Enabled, Int) =
  val (enabled, total) = acc
  instruction match
    case Instruction.Mul(left, right) =>
      (enabled, if enabled == Enabled.On then total + left * right else total)
    case Instruction.Enable  => (Enabled.On, total)
    case Instruction.Disable => (Enabled.Off, total)
end step

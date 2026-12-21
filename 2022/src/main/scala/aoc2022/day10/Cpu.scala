package aoc2022.day10

/** The value of register X during each executed cycle, in order.
  *
  * A noop occupies one cycle; an addx occupies two cycles with X unchanged until the second
  * completes.
  */
def cycleXValues(instructions: Seq[Instruction]): Seq[Int] = instructions
  .foldLeft((1, List.empty[Int])) { case ((x, reversed), instruction) =>
    instruction match
      case Instruction.Noop        => (x, x :: reversed)
      case Instruction.Addx(value) => (x + value, x :: x :: reversed)
  }._2.reverse
end cycleXValues

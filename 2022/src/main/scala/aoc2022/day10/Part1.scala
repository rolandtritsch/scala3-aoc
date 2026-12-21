package aoc2022.day10

/** Cycles at which the signal strength is sampled: 20, then every 40 cycles through 220. */
private val sampledCycles: Seq[Int] = (20 to 220 by 40).toSeq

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

/** Sum the signal strength (cycle number times X) at the six sampled cycles. */
def part1(input: Input): Int = cycleXValues(input.instructions).zipWithIndex
  .collect { case (x, index) if sampledCycles.contains(index + 1) => (index + 1) * x }.sum

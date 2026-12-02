package aoc2018.day19

/** @return the value left in register 0 when the program halts with register 0 starting at 1. */
def part2(program: Program): Int =
  val target = divisorTarget(program)
  divisorSum(target)

/** Run the program from register 0 = 1 until it first returns to instruction 1, then read register 1.
  *
  * When register 0 starts at 1 the program runs an initialization section that builds a large
  * number in register 1, then jumps back to instruction 1 to enter a nested loop over that number.
  * The first time the instruction pointer is about to run instruction 1, register 1 already holds
  * the finalized target value whose divisors the loop sums.
  */
private def divisorTarget(program: Program): Int =
  @scala.annotation.tailrec
  def loop(ip: Int, registers: Vector[Int]): Int =
    val instruction = program.instructions(ip)
    val withPointer = registers.updated(program.ipBinding, ip)
    val executed =
      execute(instruction.opcode, withPointer, instruction.a, instruction.b, instruction.c)
    val next = executed(program.ipBinding) + 1
    if next == 1 then executed(1) else loop(next, executed)
  end loop

  loop(0, Vector.fill(RegisterCount)(0).updated(0, 1))
end divisorTarget

/** The sum of all positive divisors of `n`. */
private def divisorSum(n: Int): Int = (1 to math.sqrt(n.toDouble).toInt).withFilter(n % _ == 0)
  .flatMap(d => if d == n / d then Seq(d) else Seq(d, n / d)).sum

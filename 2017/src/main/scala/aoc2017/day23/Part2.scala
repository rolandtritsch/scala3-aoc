package aoc2017.day23

/** Final value of register `h` after the program runs to completion with register `a` set to 1.
  *
  * With debug mode off, the program stops counting `mul` invocations and instead performs a
  * trial-division primality test. Registers `b` and `c` delimit an arithmetic progression of
  * candidate values advanced by a fixed step, and each candidate is searched for a factor pair `d`,
  * `e` in `[2, b)`; `h` is incremented for every candidate that has one (i.e. is composite). The
  * naive double loop is too slow to run directly, so the bounds and step are read from the input
  * and the composite members are counted with a direct primality check.
  */
def part2(input: Input): Long =
  val instructions = input.instructions

  // Each constant is written exactly once by the day-23 program, so the partial
  // function matches a single instruction.
  val initialB = operand(instructions) { case Instruction.Set('b', Value.Literal(n)) => n }
  val multiplier = operand(instructions) { case Instruction.Mul('b', Value.Literal(n)) => n }
  val cOffset = operand(instructions) { case Instruction.Sub('c', Value.Literal(n)) => -n }

  // The two `sub b` instructions are the initial enlargement and the loop step, in that order.
  val Seq(enlargement, step) = instructions.collect { case Instruction.Sub('b', Value.Literal(n)) =>
    -n
  }

  val lower = initialB * multiplier + enlargement
  val upper = lower + cOffset

  (lower to upper by step.toInt).count(candidate => !isPrime(candidate)).toLong
end part2

/** The literal argument of the single instruction matched by the partial function. */
private def operand(instructions: Vector[Instruction])(
    extract: PartialFunction[Instruction, Long]
): Long = instructions.collectFirst(extract).get

private def isPrime(n: Long): Boolean =
  if n < 2 then false else (2L to math.sqrt(n.toDouble).toLong).forall(divisor => n % divisor != 0)

package aoc2016.day25

import scala.annotation.tailrec

/** Number of leading clock values that must alternate `0, 1, 0, 1, ...` before a candidate is
  * accepted. The real program never halts, so a long verified prefix stands in for "forever".
  */
private val RequiredOutputs = 1000

/** Upper bound on executed instructions for a single candidate. A wrong seed either transmits a
  * mismatched value quickly or loops without transmitting; the cap turns the latter into a reject.
  */
private val StepBudget = 50_000_000

/** The lowest positive integer that initialises register `a` so the program transmits an endless
  * `0, 1, 0, 1, ...` clock signal.
  */
def part1(instructions: Seq[Instruction]): Int =
  val program = instructions.toVector
  @tailrec
  def search(candidate: Int): Int =
    if producesClock(program, candidate) then candidate else search(candidate + 1)

  search(1)
end part1

/** Whether starting register `a` at `candidate` yields the alternating clock for
  * [[RequiredOutputs]] values. The run stops at the first mismatch, at the required length, or when
  * the step budget is exhausted (a reject).
  */
private def producesClock(program: Vector[Instruction], candidate: Int): Boolean =
  @tailrec
  def loop(programCounter: Int, registers: Registers, produced: Int, steps: Int): Boolean =
    if produced >= RequiredOutputs then true
    else if steps >= StepBudget then false
    else
      program.lift(programCounter) match
        case None              => false
        case Some(instruction) =>
          val (nextCounter, nextRegisters, output) =
            step(instruction, programCounter, program, registers)
          output match
            case Some(value) if value == produced % 2 =>
              loop(nextCounter, nextRegisters, produced + 1, steps + 1)
            case Some(_) => false
            case None    => loop(nextCounter, nextRegisters, produced, steps + 1)
  end loop

  loop(0, Registers(a = candidate, b = 0, c = 0, d = 0), 0, 0)
end producesClock

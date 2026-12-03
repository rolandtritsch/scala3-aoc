package aoc2018.day21

/** @return
  *   the lowest non-negative register 0 value that halts the program in the fewest instructions.
  *
  * The program loops forever unless register 0 equals the value held in register 3 at the
  * `eqrr 3 0 5` halt check. The first value register 3 takes at that check is therefore the answer:
  * any other value would require the loop to run again, executing more instructions.
  */
def part1(program: Program): Int = firstHaltValue(program)

/** Simulate the program until the halt check (`eqrr 3 0 5`) is reached, returning the value of
  * register 3 at that moment. The check compares register 3 against register 0; when they match the
  * program halts, so the first value register 3 presents is the fewest-instruction answer.
  */
private def firstHaltValue(program: Program): Int =
  @scala.annotation.tailrec
  def loop(ip: Int, registers: Vector[Int]): Int =
    val instruction = program.instructions(ip)
    if instruction.opcode == Opcode.Eqrr && instruction.a == 3 && instruction.b == 0 then
      registers(3)
    else
      val withPointer = registers.updated(program.ipBinding, ip)
      val executed =
        execute(instruction.opcode, withPointer, instruction.a, instruction.b, instruction.c)
      loop(executed(program.ipBinding) + 1, executed)
  end loop

  loop(0, Vector.fill(RegisterCount)(0))
end firstHaltValue

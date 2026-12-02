package aoc2018.day19

/** @return the value left in register 0 when the program halts. */
def part1(program: Program): Int = run(program)(0)

private def run(program: Program): Vector[Int] =
  @scala.annotation.tailrec
  def loop(ip: Int, registers: Vector[Int]): Vector[Int] =
    if ip < 0 || ip >= program.instructions.length then registers
    else
      val instruction = program.instructions(ip)
      val withPointer = registers.updated(program.ipBinding, ip)
      val executed =
        execute(instruction.opcode, withPointer, instruction.a, instruction.b, instruction.c)
      loop(executed(program.ipBinding) + 1, executed)
  end loop

  loop(0, Vector.fill(RegisterCount)(0))
end run

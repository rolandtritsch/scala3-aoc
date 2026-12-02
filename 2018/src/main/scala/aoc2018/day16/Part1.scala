package aoc2018.day16

/** @return how many samples behave like three or more of the sixteen opcodes. */
def part1(input: Input): Int = input.samples.count(sample => matchingOpcodeCount(sample) >= 3)

private def matchingOpcodeCount(sample: Sample): Int =
  val instruction = sample.instruction
  Opcode.values.count(opcode =>
    execute(opcode, sample.before, instruction.a, instruction.b, instruction.c) == sample.after
  )

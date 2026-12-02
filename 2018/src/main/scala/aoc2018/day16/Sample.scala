package aoc2018.day16

/** A captured CPU sample: the register state before and after executing one instruction. */
final case class Sample(before: Registers, instruction: Instruction, after: Registers)

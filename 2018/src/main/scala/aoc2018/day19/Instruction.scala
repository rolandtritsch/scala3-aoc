package aoc2018.day19

/** One program instruction: an opcode followed by operands A, B, and C. */
final case class Instruction(opcode: Opcode, a: Int, b: Int, c: Int)

package aoc2018.day16

/** One device instruction: an opcode number followed by arguments A, B, and C. */
final case class Instruction(opcode: Int, a: Int, b: Int, c: Int)

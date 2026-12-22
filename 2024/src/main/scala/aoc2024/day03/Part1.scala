package aoc2024.day03

/** Sum of every `mul` result in the memory, ignoring do/don't switches. */
def part1(memory: Memory): Int = memory.instructions.collect { case Instruction.Mul(left, right) =>
  left * right
}.sum

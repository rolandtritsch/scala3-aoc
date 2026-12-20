package aoc2020.day14

/** One instruction from the docking initialization program. */
enum Instruction:
  case SetMask(mask: Mask)
  case Write(address: Long, value: Long)
end Instruction

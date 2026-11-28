package aoc2016.day23

def part1(instructions: Seq[Instruction]): Int =
  execute(instructions, Registers(a = 7, b = 0, c = 0, d = 0)).a

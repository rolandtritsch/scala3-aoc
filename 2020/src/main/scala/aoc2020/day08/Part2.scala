package aoc2020.day08

/** Repair the single corrupted jmp/nop instruction so the program terminates and return the final
  * accumulator; `None` when no single repair makes the program terminate.
  */
def part2(input: Input): Option[Int] =
  // `iterator` lets `collectFirst` stop at the first repair that terminates.
  repairCandidates(input.instructions).iterator.map(run).collectFirst {
    case Outcome.Terminated(accumulator) => accumulator
  }

/** Every program obtained by flipping exactly one jmp to nop or nop to jmp. */
private def repairCandidates(instructions: Seq[Instruction]): Seq[Seq[Instruction]] = instructions
  .zipWithIndex.flatMap { case (instruction, index) =>
    repairedInstruction(instruction).map(repaired => instructions.updated(index, repaired))
  }

/** The same instruction with jmp and nop swapped, or `None` for acc (never corrupted). */
private def repairedInstruction(instruction: Instruction): Option[Instruction] =
  instruction.operation match
    case Operation.Jmp => Some(instruction.copy(operation = Operation.Nop))
    case Operation.Nop => Some(instruction.copy(operation = Operation.Jmp))
    case Operation.Acc => None

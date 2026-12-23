package aoc2026.day11

/** Execute every instruction from top to bottom, returning the final accumulator. */
def executeSoftware(software: Software, initial: Long): Long = software.instructions
  .foldLeft(initial)((acc, instruction) => execute(instruction, acc))

/** Run one instruction, leaving the accumulator unchanged when its condition fails. */
def execute(instruction: Instruction, acc: Long): Long = instruction match
  case Instruction.Add(amount, condition) => if enabled(condition, acc) then acc + amount else acc
  case Instruction.SubtractFrom(value, condition) =>
    if enabled(condition, acc) then value - acc else acc

/** Whether an optional condition lets the instruction run. */
private def enabled(condition: Option[Condition], acc: Long): Boolean = condition
  .forall(holds(_, acc))

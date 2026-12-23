package aoc2026.day10

/** One broadcast instruction: every robot in a group receives it at once. */
enum Instruction:
  /** Move one cell up, when the cell above the robot is walkable. */
  case Up

  /** Move one cell down, when the cell below the robot is walkable. */
  case Down

  /** Move one cell left, when the cell to the robot's left is walkable. */
  case Left

  /** Move one cell right, when the cell to the robot's right is walkable. */
  case Right
end Instruction

/** Grid offset of one instruction. */
def instructionOffset(instruction: Instruction): (Int, Int) = instruction match
  case Instruction.Up    => (-1, 0)
  case Instruction.Down  => (1, 0)
  case Instruction.Left  => (0, -1)
  case Instruction.Right => (0, 1)

/** Every broadcast instruction, in a fixed order. */
val allInstructions: Vector[Instruction] = Instruction.values.toVector

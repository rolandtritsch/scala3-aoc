package aoc2022.day22

/** One step of the monkeys' path: move forward a number of tiles or turn in place. */
enum Instruction:
  case Move(steps: Int)
  case Turn(direction: TurnDirection)
end Instruction

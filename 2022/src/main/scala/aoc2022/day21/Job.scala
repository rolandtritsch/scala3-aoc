package aoc2022.day21

/** A monkey's job: either yell a fixed number or wait for two monkeys and apply an operation. */
enum Job:
  case Yell(value: BigInt)
  case Wait(operation: Operation, left: MonkeyName, right: MonkeyName)
end Job

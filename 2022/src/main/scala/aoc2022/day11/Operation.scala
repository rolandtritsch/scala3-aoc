package aoc2022.day11

/** How a monkey transforms the worry level of an inspected item. */
enum Operation:
  case Add(amount: BigInt)
  case Multiply(factor: BigInt)
  case Square
end Operation

/** Apply a monkey's operation to one item's worry level. */
def operate(operation: Operation, worry: BigInt): BigInt = operation match
  case Operation.Add(amount)      => worry + amount
  case Operation.Multiply(factor) => worry * factor
  case Operation.Square           => worry * worry

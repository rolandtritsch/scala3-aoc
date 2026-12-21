package aoc2022.day21

/** One operation on the path from `root`'s unknown monkey down to `humn`.
  *
  * Records which operand is still unknown and the value already resolved for its sibling, so the
  * operation can be inverted while walking down that path.
  */
enum Step:
  case UnknownLeft(operation: Operation, knownRight: BigInt)
  case UnknownRight(operation: Operation, knownLeft: BigInt)
end Step

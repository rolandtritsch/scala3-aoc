package aoc2020.day08

/** One boot-code instruction: an operation plus its signed offset or increment. */
final case class Instruction(operation: Operation, argument: Int)

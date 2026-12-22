package aoc2024.day24

/** A gate combining two input wires into one output wire. */
final case class Gate(first: Wire, operation: Operation, second: Wire, output: Wire)

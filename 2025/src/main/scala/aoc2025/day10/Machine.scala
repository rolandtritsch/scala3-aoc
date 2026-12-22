package aoc2025.day10

/** One factory machine: its target lights, button wiring, and joltage requirements. */
final case class Machine(diagram: LightDiagram, buttons: Seq[Button], joltages: Seq[Int])

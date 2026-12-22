package aoc2024.day17

/** A validated program of decoded instructions together with its raw 3-bit values; instructions sit
  * at even token positions.
  */
final case class Program(instructions: Vector[Instruction], values: Vector[Int])

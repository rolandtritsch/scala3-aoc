package aoc2021.day24

/** The instructions that run on one model-number digit: from an `inp` up to, but not including, the
  * next one.
  */
final case class Block(instructions: Seq[Instr])
end Block

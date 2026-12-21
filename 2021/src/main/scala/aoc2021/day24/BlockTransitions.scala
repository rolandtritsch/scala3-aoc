package aoc2021.day24

/** Every `z` transition of one block, keyed by the incoming `z`'s residue modulo the block modulus
  * and by the digit fed to the block.
  */
final case class BlockTransitions(modulus: Long, transitions: Map[(Long, Long), Transition])
end BlockTransitions

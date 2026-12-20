package aoc2020.day14

/** Number of bits in every docking mask. */
val MaskWidth: Int = 36

/** A validated 36-bit mask, stored most-significant bit first. */
final case class Mask(bits: Seq[MaskBit])

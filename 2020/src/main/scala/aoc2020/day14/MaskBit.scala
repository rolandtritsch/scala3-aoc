package aoc2020.day14

/** One bit of a 36-bit mask: overwrite with zero or one, or leave the bit unchanged (floating). */
enum MaskBit:
  case Zero, One, Floating
end MaskBit

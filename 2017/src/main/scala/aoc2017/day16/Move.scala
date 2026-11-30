package aoc2017.day16

/** The number of programs in the line; they are named `a` through `p`. */
val programCount: Int = 16

/** The programs' names, one lowercase letter each, in starting order. */
val programNames: Seq[Char] = (0 until programCount).map(i => ('a' + i).toChar)

/** A single dance move. Positions are zero-based; names are lowercase program letters. */
enum Move:
  /** Move the last `size` programs to the front, preserving their order. */
  case Spin(size: Int)

  /** Swap the programs standing at positions `a` and `b`. */
  case Exchange(a: Int, b: Int)

  /** Swap the programs named `a` and `b`. */
  case Partner(a: Char, b: Char)
end Move

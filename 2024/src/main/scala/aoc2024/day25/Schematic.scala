package aoc2024.day25

/** A validated schematic for one lock or key. */
enum Schematic:
  /** A lock, whose columns descend from the filled top row. */
  case Lock(heights: Seq[Int])

  /** A key, whose columns rise from the filled bottom row. */
  case Key(heights: Seq[Int])
end Schematic

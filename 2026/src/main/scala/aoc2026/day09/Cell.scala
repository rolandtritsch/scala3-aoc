package aoc2026.day09

/** One cell of the mainboard sketch. */
enum Cell:
  /** An obstruction that no trace can pass through. */
  case Obstruction

  /** A damaged trace whose original shape is unknown. */
  case Damaged

  /** A trace whose shape is still intact. */
  case Trace(shape: TraceShape)
end Cell

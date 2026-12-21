package aoc2022.day17

/** Settled rows as bitmasks (bit x means column x is filled), bottom row first.
  *
  * `Vector` keeps row indexing and the top-row slice needed for cycle detection cheap while still
  * growing the tower persistently, one landed rock at a time.
  */
final case class Tower(rows: Vector[Int], nextJet: Long)
end Tower

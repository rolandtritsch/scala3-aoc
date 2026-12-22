package aoc2025.day07

/** A rectangular manifold diagram, with the column where the beam enters in its first row. */
final case class Manifold(rows: Seq[Seq[Cell]], startColumn: Int)

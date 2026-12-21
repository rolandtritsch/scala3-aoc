package aoc2023.day23

/** Compressed trail graph: each junction maps to the corridors leaving it. */
final case class Graph(edges: Map[Position, Seq[Edge]])

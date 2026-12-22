package aoc2025.day12

/** One region under a tree: its grid size and the presents that must fit inside it. */
final case class Region(width: Int, height: Int, demands: Seq[Demand])

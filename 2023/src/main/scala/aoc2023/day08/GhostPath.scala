package aoc2023.day08

/** One ghost's walk, recorded from its start until a (node, instruction index) state repeats.
  *
  * `prefix` stores whether each step before the repeat lands on a Z node; `cycle` stores the same
  * for one pass through the repeating part of the walk.
  */
final case class GhostPath(prefix: IndexedSeq[Boolean], cycle: IndexedSeq[Boolean])

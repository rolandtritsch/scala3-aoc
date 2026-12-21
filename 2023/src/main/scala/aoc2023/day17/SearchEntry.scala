package aoc2023.day17

/** A queued search step: the heat loss incurred to reach a crucible. */
final case class SearchEntry(heatLoss: Int, crucible: Crucible)

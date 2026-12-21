package aoc2021.day23

/** The number of hallway cells between the two outer walls. */
private[day23] val hallwayLength: Int = 11

/** The number of side rooms in the burrow, matching the species count. */
private[day23] val roomCount: Int = 4

/** Hallway columns directly outside a room; amphipods pass through but never stop here. */
private[day23] val roomEntranceColumns: Set[Int] = Set(2, 4, 6, 8)

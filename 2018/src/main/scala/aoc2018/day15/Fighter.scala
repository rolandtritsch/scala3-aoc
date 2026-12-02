package aoc2018.day15

/** A combatant in the cave, identified by a stable `id`, with its faction, hit points, and square.
  */
final case class Fighter(id: Int, faction: Faction, hitPoints: Int, pos: Pos)

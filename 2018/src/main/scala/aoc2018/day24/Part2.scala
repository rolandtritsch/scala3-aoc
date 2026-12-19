package aoc2018.day24

/** Day 24, part 2: find the smallest boost to the immune system's attack damage such that the
  * immune system wins, and return how many units it has left.
  */
def part2(groups: Seq[Group]): Int =
  val immuneBase = groups.filter(_.army == ArmyType.ImmuneSystem)
  val infection = groups.filter(_.army == ArmyType.Infection)

  Iterator
    .from(1)
    .map { boost =>
      val boosted = immuneBase.map(g => g.copy(attackDamage = g.attackDamage + boost))
      val survivors = simulate(boosted ++ infection)
      val immuneWins = survivors.nonEmpty && survivors.forall(_.army == ArmyType.ImmuneSystem)
      (boost, immuneWins, survivors.filter(_.army == ArmyType.ImmuneSystem).map(_.units).sum)
    }
    .find { case (_, wins, _) => wins }
    .map { case (_, _, count) => count }
    .getOrElse(0)
end part2

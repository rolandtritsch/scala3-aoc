package aoc2018.day24

import scala.annotation.tailrec

/** Day 24, part 1: simulate the immune system fight and return the number of units in the winning
  * army.
  */
def part1(groups: Seq[Group]): Int =
  val winner = simulate(groups)
  winner.map(_.units).sum

/** Calculate the damage an attacking group would deal to a defending group. */
private def damageTo(attacker: Group, defender: Group): Int =
  if defender.immunities.contains(attacker.attackType) then 0
  else if defender.weaknesses.contains(attacker.attackType) then attacker.effectivePower * 2
  else attacker.effectivePower

/** Run the full combat simulation and return the surviving groups. */
private def simulate(groups: Seq[Group]): Seq[Group] =
  // Assign stable indices so we can track groups across mutations.
  val indexed = groups.zipWithIndex

  @tailrec
  def loop(alive: Seq[(Group, Int)]): Seq[Group] =
    val immune = alive.filter((g, _) => g.army == ArmyType.ImmuneSystem)
    val infection = alive.filter((g, _) => g.army == ArmyType.Infection)

    if immune.isEmpty || infection.isEmpty then alive.map((g, _) => g)
    else
      val beforeTotal = alive.map((g, _) => g.units).sum

      // ---- target selection ----
      val sorted = alive.sortBy((g, _) => (-g.effectivePower, -g.initiative))

      val (targetMap, _) = sorted.foldLeft((Map.empty[Int, Int], Set.empty[Int])) {
        case ((tmap, usedIds), (attacker, aIdx)) =>
          val enemies = alive
            .filter((e, eIdx) => e.army != attacker.army && !usedIds.contains(eIdx))
          if enemies.isEmpty then (tmap, usedIds)
          else
            enemies.map((e, eIdx) => (e, eIdx, damageTo(attacker, e)))
              .filter((_, _, dmg) => dmg > 0).maxByOption { case (e, _, dmg) =>
                (dmg, e.effectivePower, e.initiative)
              } match
              case Some((_, tIdx, _)) => (tmap + (aIdx -> tIdx), usedIds + tIdx)
              case None               => (tmap, usedIds)
      }

      // ---- attacking phase ----
      // Groups attack in decreasing initiative order.
      val attackOrder = alive.filter((g, idx) => targetMap.contains(idx))
        .sortBy((g, _) => -g.initiative)

      val idxToGroup: Map[Int, Group] = alive.map((g, idx) => (idx, g)).toMap
      val afterAttacks = attackOrder.foldLeft(idxToGroup) { case (currentMap, (_, aIdx)) =>
        currentMap.get(aIdx) match
          case Some(currentAttacker) if currentAttacker.isAlive =>
            targetMap.get(aIdx) match
              case Some(tIdx) => currentMap.get(tIdx) match
                  case Some(target) if target.isAlive =>
                    val dmg = damageTo(currentAttacker, target)
                    val unitsKilled = dmg / target.hitPoints
                    if unitsKilled > 0 then
                      currentMap.updated(tIdx, target.copy(units = target.units - unitsKilled))
                    else currentMap
                  case _ => currentMap
              case _ => currentMap
          case _ => currentMap
      }

      val nextAlive = afterAttacks.toSeq.map((idx, g) => (g, idx)).filter((g, _) => g.isAlive)
      val afterTotal = nextAlive.map((g, _) => g.units).sum

      // Stalemate: no units were killed this round
      if afterTotal == beforeTotal then nextAlive.map((g, _) => g) else loop(nextAlive)
    end if
  end loop

  loop(indexed)
end simulate

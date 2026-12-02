package aoc2018.day15

import scala.annotation.tailrec

/** Day 15, part 2: find the lowest Elf attack power (at least 4) that wins the battle without a
  * single Elf dying, and report that battle's outcome.
  *
  * Goblins always attack for 3. A battle is won cleanly when every starting Elf survives to the end
  * (which also means no Goblins remain). Raising the Elves' attack power only ever helps them, so
  * the first power scanning up from 4 that keeps every Elf alive is the answer.
  */
def part2(cave: Cave): Int =
  val elves = cave.fighters.count(_.faction == Faction.Elf)
  search(cave, elves, 4)

@tailrec
private def search(cave: Cave, elves: Int, power: Int): Int =
  val result = battle(cave, attackPowerOf(power))
  if result.survivors.count(_.faction == Faction.Elf) == elves then
    result.completedRounds * result.survivors.map(_.hitPoints).sum
  else search(cave, elves, power + 1)

private def attackPowerOf(elfPower: Int): Fighter => Int =
  fighter => if fighter.faction == Faction.Elf then elfPower else 3

package aoc2018.day15

/** Day 15, part 1: resolve the goblin/elf battle under the strict combat rules and report its
  * outcome.
  *
  * Each round, living fighters take turns in reading order. A turn first moves the fighter one step
  * toward its nearest reachable enemy, then attacks an adjacent enemy. Combat ends the moment a
  * fighter takes a turn and finds no enemies left; that final, partial round is not counted. The
  * outcome is the completed rounds times the remaining fighters' total hit points.
  */
def part1(cave: Cave): Int =
  val result = battle(cave, _ => 3)
  result.completedRounds * result.survivors.map(_.hitPoints).sum

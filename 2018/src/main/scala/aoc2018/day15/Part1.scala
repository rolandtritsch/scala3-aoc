package aoc2018.day15

import scala.annotation.tailrec

/** Day 15, part 1: resolve the goblin/elf battle under the strict combat rules and report its
  * outcome.
  *
  * Each round, living fighters take turns in reading order. A turn first moves the fighter one step
  * toward its nearest reachable enemy, then attacks an adjacent enemy. Combat ends the moment a
  * fighter takes a turn and finds no enemies left; that final, partial round is not counted. The
  * outcome is the completed rounds times the remaining fighters' total hit points.
  */
def part1(cave: Cave): Int = fight(cave, attackPowerOf = _ => 3)

private def fight(cave: Cave, attackPowerOf: Fighter => Int): Int = run(cave, attackPowerOf, 0)

@tailrec
private def run(cave: Cave, attackPowerOf: Fighter => Int, completedRounds: Int): Int =
  doRound(cave, attackPowerOf) match
    case Round.Completed(next) => run(next, attackPowerOf, completedRounds + 1)
    case Round.Ended(next)     => completedRounds * next.fighters.map(_.hitPoints).sum

private def doRound(cave: Cave, attackPowerOf: Fighter => Int): Round =
  val order = cave.fighters.sortBy(f => (f.pos.row, f.pos.col)).map(_.id)
  takeTurns(cave, order, attackPowerOf)

@tailrec
private def takeTurns(cave: Cave, order: Seq[Int], attackPowerOf: Fighter => Int): Round =
  order match
    case Seq()      => Round.Completed(cave)
    case id +: rest => cave.fighters.find(_.id == id) match
        case None          => takeTurns(cave, rest, attackPowerOf)
        case Some(fighter) =>
          if cave.fighters.exists(_.faction != fighter.faction) then
            takeTurns(takeTurn(cave, fighter, attackPowerOf), rest, attackPowerOf)
          else Round.Ended(cave)
end takeTurns

private def takeTurn(cave: Cave, fighter: Fighter, attackPowerOf: Fighter => Int): Cave =
  val enemies = cave.fighters.filter(_.faction != fighter.faction)
  val moved =
    if enemies.exists(e => adjacent(e.pos, fighter.pos)) then fighter
    else fighter.copy(pos = moveStep(cave, fighter, enemies))
  chooseTarget(moved.pos, enemies) match
    case None => cave.copy(fighters = cave.fighters.map(f => if f.id == moved.id then moved else f))
    case Some(target) =>
      val remaining = target.hitPoints - attackPowerOf(moved)
      if remaining <= 0 then
        cave.copy(fighters = cave.fighters.filterNot(_.id == target.id).map { f =>
          if f.id == moved.id then moved else f
        })
      else
        cave.copy(fighters = cave.fighters.map {
          case f if f.id == moved.id  => moved
          case f if f.id == target.id => target.copy(hitPoints = remaining)
          case f                      => f
        })
end takeTurn

private def moveStep(cave: Cave, fighter: Fighter, enemies: Seq[Fighter]): Pos =
  val blocked = cave.walls ++ cave.fighters.filterNot(_.id == fighter.id).map(_.pos)
  val targets = enemies.flatMap(e => neighbours(e.pos)).toSet.diff(blocked)
  if targets.isEmpty then fighter.pos
  else
    val distances = distancesFrom(fighter.pos, blocked)
    val reachable = targets.filter(distances.contains)
    reachable.map(distances).minOption match
      case None          => fighter.pos
      case Some(nearest) =>
        val chosen = reachable.filter(distances(_) == nearest).minBy(p => (p.row, p.col))
        stepToward(fighter.pos, chosen, blocked)
end moveStep

private def stepToward(from: Pos, to: Pos, blocked: Set[Pos]): Pos =
  val distances = distancesFrom(to, blocked)
  val distance = distances.getOrElse(from, -1)
  neighbours(from).filterNot(blocked.contains).find(p => distances.get(p).contains(distance - 1))
    .getOrElse(from)

private def chooseTarget(pos: Pos, enemies: Seq[Fighter]): Option[Fighter] = enemies
  .filter(e => adjacent(e.pos, pos)).minByOption(e => (e.hitPoints, e.pos.row, e.pos.col))

private def adjacent(a: Pos, b: Pos): Boolean = math.abs(a.row - b.row) + math.abs(a.col - b.col) ==
  1

private def distancesFrom(start: Pos, blocked: Set[Pos]): Map[Pos, Int] =
  @tailrec
  def step(queue: List[(Pos, Int)], seen: Set[Pos], result: Map[Pos, Int]): Map[Pos, Int] =
    queue match
      case Nil                     => result
      case (pos, distance) :: rest =>
        val next = neighbours(pos).filter(p => !blocked.contains(p) && !seen.contains(p))
        step(
          rest ++ next.map(p => (p, distance + 1)),
          seen ++ next,
          next.foldLeft(result)((acc, p) => acc.updated(p, distance + 1)),
        )
  end step

  step(List((start, 0)), Set(start), Map(start -> 0))
end distancesFrom

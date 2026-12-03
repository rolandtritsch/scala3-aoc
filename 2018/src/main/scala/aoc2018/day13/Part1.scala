package aoc2018.day13

import scala.annotation.tailrec

/** Day 13, part 1: the location of the first collision between any two mine carts.
  *
  * Each tick, carts move one step in reading order. A cart turns at intersections (left, straight,
  * right, repeating) and follows curves as dictated by the track, which is fixed. The first tick in
  * which two carts occupy the same square is the crash.
  */
def part1(mine: Mine): String =
  val crash = firstCrash(mine.carts, mine.tracks)
  s"${crash.x},${crash.y}"

@tailrec
private def firstCrash(carts: Seq[Cart], tracks: Map[Pos, Track]): Pos =
  advanceTick(carts, tracks) match
    case TickOutcome.Collision(pos) => pos
    case TickOutcome.Advanced(next) => firstCrash(next, tracks)

private def advanceTick(carts: Seq[Cart], tracks: Map[Pos, Track]): TickOutcome =
  step(carts, Seq.empty, carts.map(_.pos).toSet, tracks)

@tailrec
private def step(
    remaining: Seq[Cart],
    moved: Seq[Cart],
    occupied: Set[Pos],
    tracks: Map[Pos, Track],
): TickOutcome = remaining match
  case Seq()        => TickOutcome.Advanced(moved)
  case cart +: rest =>
    val next = moveCart(cart, tracks)
    if occupied.contains(next.pos) then TickOutcome.Collision(next.pos)
    else step(rest, moved :+ next, occupied - cart.pos + next.pos, tracks)
end step

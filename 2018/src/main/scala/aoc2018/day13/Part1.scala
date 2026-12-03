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

private def moveCart(cart: Cart, tracks: Map[Pos, Track]): Cart =
  val nextPos = stepPos(cart.pos, cart.facing)
  tracks.get(nextPos) match
    case None                     => cart.copy(pos = nextPos)
    case Some(Track.Intersection) =>
      val newFacing = (cart.intersectionCount % 3) match
        case 0 => turnLeft(cart.facing)
        case 1 => cart.facing
        case 2 => turnRight(cart.facing)
      cart.copy(pos = nextPos, facing = newFacing, intersectionCount = cart.intersectionCount + 1)
    case Some(Track.CurveSlash)     => cart.copy(pos = nextPos, facing = curveSlash(cart.facing))
    case Some(Track.CurveBackslash) => cart
        .copy(pos = nextPos, facing = curveBackslash(cart.facing))
    case Some(Track.Horizontal | Track.Vertical) => cart.copy(pos = nextPos)
end moveCart

private def stepPos(pos: Pos, facing: Direction): Pos = facing match
  case Direction.Up    => Pos(pos.x, pos.y - 1)
  case Direction.Down  => Pos(pos.x, pos.y + 1)
  case Direction.Left  => Pos(pos.x - 1, pos.y)
  case Direction.Right => Pos(pos.x + 1, pos.y)

private def turnLeft(facing: Direction): Direction = facing match
  case Direction.Up    => Direction.Left
  case Direction.Left  => Direction.Down
  case Direction.Down  => Direction.Right
  case Direction.Right => Direction.Up

private def turnRight(facing: Direction): Direction = facing match
  case Direction.Up    => Direction.Right
  case Direction.Right => Direction.Down
  case Direction.Down  => Direction.Left
  case Direction.Left  => Direction.Up

private def curveSlash(facing: Direction): Direction = facing match
  case Direction.Up    => Direction.Right
  case Direction.Right => Direction.Up
  case Direction.Down  => Direction.Left
  case Direction.Left  => Direction.Down

private def curveBackslash(facing: Direction): Direction = facing match
  case Direction.Up    => Direction.Left
  case Direction.Left  => Direction.Up
  case Direction.Down  => Direction.Right
  case Direction.Right => Direction.Down

package aoc2018.day13

import scala.annotation.tailrec

/** Day 13, part 2: the location of the last cart after every other cart has been removed.
  *
  * Carts tick exactly as in part 1, but the moment two carts occupy the same square both are
  * removed immediately. Within a tick a cart moves once in reading order; a collision removes the
  * mover and the cart it struck, whether that cart already moved this tick or is still waiting.
  * Moving continues until a tick ends with a single cart, whose location is the answer.
  */
def part2(mine: Mine): String =
  val survivor = lastCart(mine.carts, mine.tracks)
  s"${survivor.x},${survivor.y}"

@tailrec
private def lastCart(carts: Seq[Cart], tracks: Map[Pos, Track]): Pos =
  val advanced = tick(carts, tracks)
  if advanced.size == 1 then advanced.head.pos else lastCart(advanced, tracks)

/** Advance every surviving cart one tick, removing both members of each collision as it happens. */
private def tick(carts: Seq[Cart], tracks: Map[Pos, Track]): Seq[Cart] =
  val order = carts.sortBy(cart => (cart.pos.y, cart.pos.x))
  process(order, carts.map(cart => cart.pos -> cart).toMap, tracks)

@tailrec
private def process(
    remaining: Seq[Cart],
    alive: Map[Pos, Cart],
    tracks: Map[Pos, Track],
): Seq[Cart] = remaining match
  case Seq()        => alive.values.toSeq
  case cart +: rest => alive.get(cart.pos) match
      case None          => process(rest, alive, tracks)
      case Some(current) =>
        val next = moveCart(current, tracks)
        val afterLeave = alive - current.pos
        if afterLeave.contains(next.pos) then process(rest, afterLeave - next.pos, tracks)
        else process(rest, afterLeave + (next.pos -> next), tracks)
end process

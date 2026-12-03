package aoc2018.day13

/** The result of advancing the carts one tick: either the tick ran to completion, or two carts
  * collided at the given square while the tick was still in progress.
  */
enum TickOutcome:
  case Advanced(carts: Seq[Cart])
  case Collision(pos: Pos)
end TickOutcome

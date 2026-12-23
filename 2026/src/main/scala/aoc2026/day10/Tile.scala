package aoc2026.day10

/** One cell of a robot region. */
enum Tile:
  /** Open floor a robot may walk across. */
  case Path

  /** A chunk of crystal that robots must never step on. */
  case Crystal

  /** A robot's starting position, which becomes ordinary path once it moves. */
  case Robot

  /** A shelter that can hold one robot. */
  case Shelter
end Tile

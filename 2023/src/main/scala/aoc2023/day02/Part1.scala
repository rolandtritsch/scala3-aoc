package aoc2023.day02

/** Cube supply available in the Elf's bag. */
private val bag = Reveal(12, 13, 14)

/** Whether every reveal of a game fits within the given cube supply. */
def isPossible(game: Game, supply: Reveal): Boolean = game.reveals.forall(reveal =>
  reveal.red <= supply.red && reveal.green <= supply.green && reveal.blue <= supply.blue
)

/** Sum of ids of the games possible with 12 red, 13 green, and 14 blue cubes. */
def part1(games: Seq[Game]): Long = games
  .collect { case game if isPossible(game, bag) => game.id.toLong }.sum

package aoc2023.day02

/** Fewest cubes of each color that make every reveal of a game possible. */
def minimumSupply(game: Game): Reveal = game.reveals.foldLeft(Reveal(0, 0, 0)) { (supply, reveal) =>
  Reveal(supply.red.max(reveal.red), supply.green.max(reveal.green), supply.blue.max(reveal.blue))
}

/** Power of a cube supply: its three color counts multiplied together. */
def power(supply: Reveal): Long = supply.red.toLong * supply.green.toLong * supply.blue.toLong

/** Sum of the powers of every game's minimum cube supply. */
def part2(games: Seq[Game]): Long = games.map(game => power(minimumSupply(game))).sum

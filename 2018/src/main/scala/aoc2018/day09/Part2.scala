package aoc2018.day09

/** Winning score when the last marble is worth 100 times more than the original game. */
def part2(game: Game): Long = highScore(game.copy(lastMarble = game.lastMarble * 100))

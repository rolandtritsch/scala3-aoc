package aoc2018.day09

import aoc2018.util.AocError

/** A marble game: how many players take turns and the highest-numbered marble to be placed. */
final case class Game(players: Int, lastMarble: Int)

private val gamePattern = """^(\d+) players; last marble is worth (\d+) points$""".r

/** Parse a single `N players; last marble is worth M points` description into a [[Game]]. */
def parse(filename: String, input: String): Either[AocError, Game] = input.trim match
  case gamePattern(playersRaw, lastMarbleRaw) =>
    for
      players <- positive(filename, "players", playersRaw)
      lastMarble <- natural(filename, "last marble", lastMarbleRaw)
    yield Game(players, lastMarble)
  case _ => Left(
      AocError
        .ParseError(filename, s"expected 'N players; last marble is worth M points': ${input.trim}")
    )
end parse

private def positive(filename: String, field: String, raw: String): Either[AocError, Int] = raw
  .toIntOption.filter(_ > 0)
  .toRight(AocError.ParseError(filename, s"$field must be a positive integer: $raw"))

private def natural(filename: String, field: String, raw: String): Either[AocError, Int] = raw
  .toIntOption.filter(_ >= 0)
  .toRight(AocError.ParseError(filename, s"$field must be a non-negative integer: $raw"))

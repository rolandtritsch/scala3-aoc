package aoc2021.day21

/** One player's pawn position and accumulated score. */
final case class Player(position: Position, score: Int)
end Player

/** Move a player's pawn by `steps` and add the stopping space to their score. */
private[day21] def advance(player: Player, steps: Int): Player =
  val nextPosition = movePosition(player.position, steps)
  Player(nextPosition, player.score + positionValue(nextPosition))

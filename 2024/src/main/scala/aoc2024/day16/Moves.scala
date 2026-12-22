package aoc2024.day16

/** The direction 180 degrees from `direction`. */
def opposite(direction: Direction): Direction = direction match
  case Direction.North => Direction.South
  case Direction.East  => Direction.West
  case Direction.South => Direction.North
  case Direction.West  => Direction.East

/** The forward move and both 90-degree rotations available from `state`. */
def transitions(maze: Maze, state: ReindeerState): Seq[(ReindeerState, Int)] =
  val ahead = step(state.position, state.facing)
  val forward: Seq[(ReindeerState, Int)] =
    if isOpen(maze, ahead) then Seq((ReindeerState(ahead, state.facing), 1)) else Seq.empty
  val turns = Seq(
    (ReindeerState(state.position, turnClockwise(state.facing)), 1000),
    (ReindeerState(state.position, turnCounterClockwise(state.facing)), 1000),
  )
  turns ++ forward
end transitions

/** The states that can reach `state` in one move or rotation, with each edge's cost. */
def reverseTransitions(maze: Maze, state: ReindeerState): Seq[(ReindeerState, Int)] =
  val behind = step(state.position, opposite(state.facing))
  val backward: Seq[(ReindeerState, Int)] =
    if isOpen(maze, behind) then Seq((ReindeerState(behind, state.facing), 1)) else Seq.empty
  val turns = Seq(
    (ReindeerState(state.position, turnClockwise(state.facing)), 1000),
    (ReindeerState(state.position, turnCounterClockwise(state.facing)), 1000),
  )
  turns ++ backward
end reverseTransitions

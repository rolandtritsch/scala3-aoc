package aoc2022.day23

/** The four directions in the order Elves consider them at the start of round 0. */
private val baseDirections: Seq[Direction] =
  Seq(Direction.North, Direction.South, Direction.West, Direction.East)

/** The eight adjacent offsets an Elf checks before proposing any move. */
private val adjacentOffsets: Seq[(Int, Int)] =
  Seq((-1, -1), (-1, 0), (-1, 1), (0, -1), (0, 1), (1, -1), (1, 0), (1, 1))

/** The three adjacent offsets that must be empty to propose moving in a direction. */
private def directionOffsets(direction: Direction): Seq[(Int, Int)] = direction match
  case Direction.North => Seq((-1, -1), (-1, 0), (-1, 1))
  case Direction.South => Seq((1, -1), (1, 0), (1, 1))
  case Direction.West  => Seq((-1, -1), (0, -1), (1, -1))
  case Direction.East  => Seq((-1, 1), (0, 1), (1, 1))

/** The single step taken when moving in a direction. */
private def stepOffset(direction: Direction): (Int, Int) = direction match
  case Direction.North => (-1, 0)
  case Direction.South => (1, 0)
  case Direction.West  => (0, -1)
  case Direction.East  => (0, 1)

/** Advance the Elves by one round; `round` is zero-based and rotates the direction order. */
private[day23] def stepRound(elves: Set[Position], round: Int): Set[Position] =
  val directions = rotatedDirections(round)
  val proposals = elves.toSeq
    .flatMap(elf => proposeMove(elves, elf, directions).map(destination => (elf, destination)))
  resolveProposals(elves, proposals)

/** Run the given number of rounds from the initial Elf positions. */
private[day23] def simulate(elves: Seq[Position], rounds: Int): Set[Position] = (0 until rounds)
  .foldLeft(elves.toSet)(stepRound)

/** The first one-based round in which no Elf moves. */
private[day23] def firstRoundWithoutMovement(elves: Seq[Position]): Int =
  @scala.annotation.tailrec
  def loop(current: Set[Position], round: Int): Int =
    val next = stepRound(current, round - 1)
    if next == current then round else loop(next, round + 1)
  loop(elves.toSet, 1)
end firstRoundWithoutMovement

/** Empty ground inside the smallest rectangle containing every Elf, if there is at least one. */
private[day23] def emptyGround(elves: Set[Position]): Option[Int] =
  for
    minRow <- elves.map(_.row).minOption
    maxRow <- elves.map(_.row).maxOption
    minColumn <- elves.map(_.column).minOption
    maxColumn <- elves.map(_.column).maxOption
  yield (maxRow - minRow + 1) * (maxColumn - minColumn + 1) - elves.size
end emptyGround

/** Direction order for a round: the first considered direction moves to the end each round. */
private def rotatedDirections(round: Int): Seq[Direction] =
  val shift = round % baseDirections.size
  baseDirections.drop(shift) ++ baseDirections.take(shift)

/** Where `elf` proposes to move this round, or `None` if it stays. */
private def proposeMove(
    elves: Set[Position],
    elf: Position,
    directions: Seq[Direction],
): Option[Position] =
  val neighbours = adjacentOffsets.map { case (rowDelta, columnDelta) =>
    Position(elf.row + rowDelta, elf.column + columnDelta)
  }
  if neighbours.forall(position => !elves.contains(position)) then None
  else
    directions.find(direction => directionClear(elves, elf, direction))
      .map(direction => shift(elf, stepOffset(direction)))
end proposeMove

/** Whether none of the three adjacent tiles in `direction` holds another Elf. */
private def directionClear(elves: Set[Position], elf: Position, direction: Direction): Boolean =
  directionOffsets(direction).forall { case (rowDelta, columnDelta) =>
    !elves.contains(Position(elf.row + rowDelta, elf.column + columnDelta))
  }

/** Translate a position by an offset. */
private def shift(position: Position, offset: (Int, Int)): Position = offset match
  case (rowDelta, columnDelta) => Position(position.row + rowDelta, position.column + columnDelta)

/** Move each Elf whose destination is unique; colliding Elves and stay-put Elves remain. */
private def resolveProposals(
    elves: Set[Position],
    proposals: Seq[(Position, Position)],
): Set[Position] =
  val byDestination = proposals.groupMap(_._2)(_._1)
  val movers = byDestination.collect { case (destination, Seq(elf)) => elf -> destination }
  elves.map(elf => movers.getOrElse(elf, elf))
end resolveProposals

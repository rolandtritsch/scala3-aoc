package aoc2024.day21

/** Every shortest arrow path from `start` to `end` that avoids the keypad's gap. */
def shortestPaths(
    start: KeypadPosition,
    end: KeypadPosition,
    isValid: KeypadPosition => Boolean,
): Seq[Seq[Direction]] =
  val vertical = verticalMoves(end.row - start.row)
  val horizontal = horizontalMoves(end.col - start.col)
  candidateOrders(vertical, horizontal).filter(path => pathIsValid(start, path, isValid))
end shortestPaths

/** Repeated vertical moves whose sign and count equal `delta`. */
private def verticalMoves(delta: Int): Seq[Direction] = Seq
  .fill(delta.abs)(if delta > 0 then Direction.Down else Direction.Up)

/** Repeated horizontal moves whose sign and count equal `delta`. */
private def horizontalMoves(delta: Int): Seq[Direction] = Seq
  .fill(delta.abs)(if delta > 0 then Direction.Right else Direction.Left)

/** Both axis orderings of a diagonal move, without duplicates on a straight move. */
private def candidateOrders(
    vertical: Seq[Direction],
    horizontal: Seq[Direction],
): Seq[Seq[Direction]] =
  if vertical.isEmpty || horizontal.isEmpty then Seq(vertical ++ horizontal)
  else Seq(vertical ++ horizontal, horizontal ++ vertical).distinct
end candidateOrders

/** Whether every position visited by `path` after leaving `start` is valid. */
private def pathIsValid(
    start: KeypadPosition,
    path: Seq[Direction],
    isValid: KeypadPosition => Boolean,
): Boolean = path.scanLeft(start)(movePosition).drop(1).forall(isValid)

/** Apply one arrow step to a keypad position. */
def movePosition(position: KeypadPosition, direction: Direction): KeypadPosition = direction match
  case Direction.Up    => KeypadPosition(position.row - 1, position.col)
  case Direction.Down  => KeypadPosition(position.row + 1, position.col)
  case Direction.Left  => KeypadPosition(position.row, position.col - 1)
  case Direction.Right => KeypadPosition(position.row, position.col + 1)

/** Convert an arrow path plus its activating push into a directional-keypad sequence. */
def emittedMoves(path: Seq[Direction]): Seq[DirectionalButton] = path
  .map(DirectionalButton.Move.apply) :+ DirectionalButton.Activate

/** Every shortest sequence emitted to move between two numeric-keypad buttons. */
def numericMoves(from: NumericButton, to: NumericButton): Seq[Seq[DirectionalButton]] =
  shortestPaths(numericPosition(from), numericPosition(to), isNumericPosition).map(emittedMoves)

/** Every shortest sequence emitted to move between two directional-keypad buttons. */
def directionalMoves(from: DirectionalButton, to: DirectionalButton): Seq[Seq[DirectionalButton]] =
  shortestPaths(directionalPosition(from), directionalPosition(to), isDirectionalPosition)
    .map(emittedMoves)

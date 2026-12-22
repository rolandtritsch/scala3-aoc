package aoc2024.day21

/** Directional keypad buttons, used to build cost tables over every pair. */
private val directionalButtons: Seq[DirectionalButton] = Seq(
  DirectionalButton.Move(Direction.Up),
  DirectionalButton.Move(Direction.Down),
  DirectionalButton.Move(Direction.Left),
  DirectionalButton.Move(Direction.Right),
  DirectionalButton.Activate,
)

/** Minimum top-keypad presses for each directional transition at one expansion depth. */
type DirectionalCosts = Map[(DirectionalButton, DirectionalButton), Long]

/** Build the minimum-cost table after `level` directional expansions. */
def directionalCosts(level: Int): DirectionalCosts =
  if level == 0 then levelZeroCosts() else expandedCosts(directionalCosts(level - 1))

/** Level zero counts the emitted arrow sequence directly, with no controller above it. */
private def levelZeroCosts(): DirectionalCosts = (for
  from <- directionalButtons
  to <- directionalButtons
yield (from, to) -> directionalMoves(from, to).map(_.length.toLong).min).toMap

/** Expand directional transitions one more keypad, summing the previous table's costs. */
private def expandedCosts(previous: DirectionalCosts): DirectionalCosts = (for
  from <- directionalButtons
  to <- directionalButtons
yield (from, to) ->
  directionalMoves(from, to).map(sequence => sequenceCost(sequence, previous)).min).toMap

/** Sum one emitted sequence's transitions, starting with the controller aimed at A. */
def sequenceCost(sequence: Seq[DirectionalButton], costs: DirectionalCosts): Long = sequence
  .foldLeft((DirectionalButton.Activate, 0L)) { case ((previous, total), button) =>
    (button, total + costs.getOrElse((previous, button), 0L))
  }._2

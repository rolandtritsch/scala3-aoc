package aoc2025.day04

/** A validated printing-department diagram, holding only the cells with a roll of paper. */
final case class Diagram(rolls: Set[Position])

/** The eight positions adjacent to a cell, excluding the cell itself. */
def neighbours(position: Position): Seq[Position] =
  for
    dRow <- -1 to 1
    dColumn <- -1 to 1 if dRow != 0 || dColumn != 0
  yield Position(position.row + dRow, position.column + dColumn)

/** How many of the eight adjacent positions hold a roll of paper. */
def neighbourRolls(diagram: Diagram, position: Position): Int = neighbours(position)
  .count(diagram.rolls.contains)

/** Rolls a forklift can reach right now: each has fewer than four neighbouring rolls. */
def accessibleRolls(diagram: Diagram): Set[Position] = diagram.rolls
  .filter(position => neighbourRolls(diagram, position) < 4)

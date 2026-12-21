package aoc2021.day25

import scala.annotation.tailrec

/** The index immediately east of `index`, wrapping around the right edge. */
private def eastOf(floor: SeaFloor, index: Int): Int =
  val row = index / floor.width
  val column = index % floor.width
  row * floor.width + (column + 1) % floor.width

/** The index immediately south of `index`, wrapping around the bottom edge. */
private def southOf(floor: SeaFloor, index: Int): Int =
  val row = index / floor.width
  val column = index % floor.width
  ((row + 1) % floor.height) * floor.width + column

/** Indices of every cucumber of `herd` that faces an empty destination. */
private def movers(floor: SeaFloor, herd: Cell, destination: (SeaFloor, Int) => Int): Vector[Int] =
  floor.cells.indices.collect {
    case index
      if floor.cells(index) == herd && floor.cells(destination(floor, index)) == Cell.Empty => index
  }.toVector

/** Move every cucumber in `movers` simultaneously into its destination. */
private def applyMoves(
    floor: SeaFloor,
    movers: Vector[Int],
    herd: Cell,
    destination: (SeaFloor, Int) => Int,
): SeaFloor =
  val origins = movers.toSet
  val destinations = movers.map(index => destination(floor, index)).toSet
  val cells = floor.cells.indices.map { index =>
    if origins.contains(index) then Cell.Empty
    else if destinations.contains(index) then herd
    else floor.cells(index)
  }.toVector
  floor.copy(cells = cells)
end applyMoves

/** Advance both herds once; the east herd moves before the south herd. */
private def step(floor: SeaFloor): (SeaFloor, Boolean) =
  val eastMovers = movers(floor, Cell.EastFacing, eastOf)
  val afterEast = applyMoves(floor, eastMovers, Cell.EastFacing, eastOf)
  val southMovers = movers(afterEast, Cell.SouthFacing, southOf)
  val afterSouth = applyMoves(afterEast, southMovers, Cell.SouthFacing, southOf)
  (afterSouth, eastMovers.nonEmpty || southMovers.nonEmpty)
end step

/** The first step on which no sea cucumbers move. */
def part1(input: Input): Int =
  @tailrec
  def loop(floor: SeaFloor, stepNumber: Int): Int =
    val (next, moved) = step(floor)
    if !moved then stepNumber else loop(next, stepNumber + 1)

  loop(input.floor, 1)
end part1

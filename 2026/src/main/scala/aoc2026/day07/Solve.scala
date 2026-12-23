package aoc2026.day07

import scala.annotation.tailrec

/** The coordinates of `target` when the instructions determine them uniquely.
  *
  * The instructions describe a system of linear equations over the locations' coordinates. Solving
  * the system as a whole also fixes locations that only become determined by combining several
  * relations at once, which the step-by-step propagation of already-known positions in `resolve`
  * cannot reach.
  */
def determinePosition(instructions: Seq[Instruction], target: LocationName): Option[Position] =
  for
    pivots <- echelon(equations(instructions))
    position <- uniquePosition(reduced(pivots), target)
  yield position

/** Pivot rows keyed by the location each one fixes. */
private type PivotRows = Map[LocationName, Equation]

/** The instruction system in echelon form, or `None` when its equations contradict each other. */
private def echelon(system: Seq[Equation]): Option[PivotRows] = system
  .foldLeft[Option[PivotRows]](Some(Map.empty))((pivots, equation) =>
    pivots.flatMap(rows => echelonStep(rows, equation))
  )

/** Add one equation to the echelon rows: it either cancels away or becomes a new pivot row. */
private def echelonStep(pivots: PivotRows, equation: Equation): Option[PivotRows] =
  @tailrec
  def loop(row: Equation): Option[PivotRows] = row.terms
    .minByOption((location, _) => locationNameText(location)) match
    case None                     => Option.when(isZero(row.rhs.x) && isZero(row.rhs.y))(pivots)
    case Some((location, weight)) => pivots.get(location) match
        case None        => Some(pivots.updated(location, normalised(row, location, weight)))
        case Some(pivot) => loop(subtract(row, pivot, weight))
  end loop
  loop(equation)
end echelonStep

/** The row scaled so that `location`'s coefficient, `weight`, becomes one. */
private def normalised(row: Equation, location: LocationName, weight: Fraction): Equation =
  val factor = divide(oneFraction, weight)
  Equation(
    row.terms.map((other, coefficient) => (other, times(coefficient, factor))),
    ExactPosition(times(row.rhs.x, factor), times(row.rhs.y, factor)),
  )
end normalised

/** The row with `factor` times `pivot` subtracted, dropping the terms whose coefficients cancel. */
private def subtract(row: Equation, pivot: Equation, factor: Fraction): Equation =
  val terms = pivot.terms.foldLeft(row.terms) { case (remaining, (location, coefficient)) =>
    val updated = minus(remaining.getOrElse(location, zeroFraction), times(factor, coefficient))
    if isZero(updated) then remaining - location else remaining.updated(location, updated)
  }
  Equation(
    terms,
    ExactPosition(
      minus(row.rhs.x, times(factor, pivot.rhs.x)),
      minus(row.rhs.y, times(factor, pivot.rhs.y)),
    ),
  )
end subtract

/** Reduce the echelon pivots so every pivot row's only term is its own location. */
private def reduced(pivots: PivotRows): PivotRows = pivots.keys.toSeq.sortBy(locationNameText)
  .reverse.foldLeft(pivots)(clear)

/** Subtract multiples of `location`'s pivot row from the rows fixing earlier locations. */
private def clear(rows: PivotRows, location: LocationName): PivotRows = rows.get(location)
  .fold(rows) { pivot =>
    rows.foldLeft(rows) { case (updated, (other, row)) =>
      (row.terms.get(location), locationNameText(other) < locationNameText(location)) match
        case (Some(coefficient), true) => updated.updated(other, subtract(row, pivot, coefficient))
        case _                         => updated
    }
  }
end clear

/** The position of `target` when its pivot row fixes it to whole coordinates and nothing else. */
private def uniquePosition(pivots: PivotRows, target: LocationName): Option[Position] = pivots
  .get(target).withFilter(_.terms.size == 1).flatMap { row =>
    for
      x <- wholeValue(row.rhs.x)
      y <- wholeValue(row.rhs.y)
    yield Position(x, y)
  }
end uniquePosition

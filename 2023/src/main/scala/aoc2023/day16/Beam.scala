package aoc2023.day16

import scala.annotation.tailrec

/** A beam at a position, heading in a direction. */
final case class Beam(position: Position, direction: Direction)

/** The in-bounds beams produced after a beam enters its current tile. */
def nextBeams(contraption: Contraption, beam: Beam): Seq[Beam] = tileAt(contraption, beam.position)
  .toSeq.flatMap(tile =>
    outgoingDirections(tile, beam.direction).flatMap(direction =>
      val next = step(beam.position, direction)
      if contains(contraption, next) then Seq(Beam(next, direction)) else Seq.empty
    )
  )
end nextBeams

/** Number of tiles energized when beams start from the given beams. */
def energizedCount(contraption: Contraption, starts: Seq[Beam]): Int =
  visit(contraption, starts.toList, Set.empty, Set.empty)

/** Trace every beam once per position and direction, returning the energized tile count. */
@tailrec
private def visit(
    contraption: Contraption,
    pending: List[Beam],
    seen: Set[Beam],
    energized: Set[Position],
): Int = pending match
  case head :: tail =>
    if seen.contains(head) then visit(contraption, tail, seen, energized)
    else
      val next = nextBeams(contraption, head)
      visit(contraption, tail ++ next, seen + head, energized + head.position)
  case Nil => energized.size
end visit

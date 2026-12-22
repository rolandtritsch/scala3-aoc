package aoc2025.day12

/** One present waiting to be placed, with the footprints its shape can take. */
final case class Present(shapeId: Int, footprints: Seq[Seq[Cell]], area: Int)

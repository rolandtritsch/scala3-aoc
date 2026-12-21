package aoc2023.day14

import scala.annotation.tailrec

/** Compact one cube-free run: rounded rocks settle first, then the empty space they left. */
def packSegment(segment: Seq[Cell]): Seq[Cell] =
  val rounded = segment.count(_ == Cell.Rounded)
  Vector.fill(rounded)(Cell.Rounded) ++ Vector.fill(segment.length - rounded)(Cell.Empty)

/** Tilt one column north, index 0 being the north edge: rounded rocks pile up against each cube.
  *
  * Cube rocks split the column into independent segments; within each segment the rounded rocks
  * slide as far north as the segment allows, and the empty cells end up south of them.
  */
def tiltColumn(column: Seq[Cell]): Seq[Cell] =
  @tailrec
  def loop(remaining: Seq[Cell], acc: List[Seq[Cell]]): List[Seq[Cell]] =
    val (segment, rest) = remaining.span(_ != Cell.Cube)
    if rest.isEmpty then (packSegment(segment) :: acc).reverse
    else loop(rest.tail, Seq(Cell.Cube) :: packSegment(segment) :: acc)
  loop(column, List.empty[Seq[Cell]]).flatten
end tiltColumn

/** Tilt the platform north: every column rolls toward the north edge. */
def tiltNorth(platform: Platform): Platform =
  Platform(transposed(platform).rows.map(tiltColumn).transpose)

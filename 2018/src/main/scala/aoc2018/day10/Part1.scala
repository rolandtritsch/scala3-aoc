package aoc2018.day10

import scala.annotation.tailrec

/** The message the points of light align to spell at the moment they are closest together. */
def part1(stars: Seq[Star]): String =
  val aligned = alignmentTime(stars)
  recognize(render(stars, aligned))

private def render(stars: Seq[Star], t: Int): IndexedSeq[String] =
  val positions = stars.map(star => positionAt(star, t)).toSet
  val minX = positions.map(_.x).min
  val maxX = positions.map(_.x).max
  val minY = positions.map(_.y).min
  val maxY = positions.map(_.y).max
  for y <- minY to maxY
  yield (for x <- minX to maxX yield if positions.contains(Coord(x, y)) then '#' else '.').mkString
end render

private def recognize(rows: IndexedSeq[String]): String = glyphs(rows)
  .map(glyph => Font(glyph.mkString("\n"))).mkString

private def glyphs(rows: IndexedSeq[String]): Seq[Seq[String]] =
  val width = rows.head.length
  val occupied = (0 until width).filter(column => rows.exists(row => row(column) == '#')).toList
  groupRuns(occupied).map(columns => rows.map(row => columns.map(row.apply).mkString))

private def groupRuns(values: List[Int]): List[List[Int]] =
  @tailrec
  def loop(remaining: List[Int], current: List[Int], acc: List[List[Int]]): List[List[Int]] =
    remaining match
      case Nil          => (current.reverse :: acc).reverse
      case head :: tail =>
        if current.isEmpty || head == current.head + 1 then loop(tail, head :: current, acc)
        else loop(tail, List(head), current.reverse :: acc)
  end loop
  loop(values, Nil, Nil)
end groupRuns

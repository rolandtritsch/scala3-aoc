package aoc2021.day13

/** One fold instruction at the given line coordinate along its axis. */
final case class Fold(axis: Axis, line: Int)
end Fold

/** Apply one fold, reflecting every dot past the fold line and merging overlapping dots. */
private[day13] def foldDots(dots: Set[Point], fold: Fold): Set[Point] = dots.map { point =>
  fold.axis match
    case Axis.Vertical   => Point(mirror(point.x, fold.line), point.y)
    case Axis.Horizontal => Point(point.x, mirror(point.y, fold.line))
}

/** Reflect a coordinate across the fold line when it lies past the line. */
private def mirror(coordinate: Int, line: Int): Int =
  if coordinate > line then 2 * line - coordinate else coordinate

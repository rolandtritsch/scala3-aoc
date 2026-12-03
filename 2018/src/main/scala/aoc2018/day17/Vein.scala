package aoc2018.day17

/** A vein of clay, either a vertical line (`x` fixed, `y` a range) or a horizontal line (`y` fixed,
  * `x` a range). Ranges are stored with `from <= to` whatever the input's order.
  */
enum Vein:
  case Vertical(x: Int, yFrom: Int, yTo: Int)
  case Horizontal(y: Int, xFrom: Int, xTo: Int)

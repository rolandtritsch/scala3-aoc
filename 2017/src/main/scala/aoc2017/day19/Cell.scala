package aoc2017.day19

/** One cell of the routing diagram.
  *
  * Spaces are empty, `|` and `-` are straight tube segments, `+` is a corner, and a letter marks a
  * stop the packet records without changing direction.
  */
enum Cell:
  case Vertical
  case Horizontal
  case Turn
  case Letter(name: Char)
  case Empty
end Cell

object Cell:

  def fromChar(c: Char): Option[Cell] = PartialFunction.condOpt(c) {
    case '|'                       => Cell.Vertical
    case '-'                       => Cell.Horizontal
    case '+'                       => Cell.Turn
    case ' '                       => Cell.Empty
    case l if l >= 'A' && l <= 'Z' => Cell.Letter(l)
  }
  end fromChar

end Cell

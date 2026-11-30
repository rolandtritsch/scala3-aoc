package aoc2017.day16

/** The final order of the sixteen programs after applying every dance move once. */
def part1(moves: Seq[Move]): String = dance(moves, programCount)

def dance(moves: Seq[Move], size: Int): String = moves.foldLeft(programNames.take(size))(applyMove)
  .mkString

private def applyMove(line: Seq[Char], move: Move): Seq[Char] = move match
  case Move.Spin(size)     => line.takeRight(size) ++ line.dropRight(size)
  case Move.Exchange(a, b) => line.updated(a, line(b)).updated(b, line(a))
  case Move.Partner(a, b)  =>
    val i = line.indexOf(a)
    val j = line.indexOf(b)
    line.updated(i, b).updated(j, a)
end applyMove

package aoc2017.day09

def part2(input: Input): Int =
  val chars = input.chars.map(_.value)
  chars.foldLeft((0, false, false)) { case ((count, inGarbage, cancelNext), c) =>
    if cancelNext then (count, inGarbage, false)
    else if inGarbage then
      c match
        case '!' => (count, inGarbage, true)
        case '>' => (count, false, false)
        case _   => (count + 1, inGarbage, false)
    else
      c match
        case '<' => (count, true, false)
        case _   => (count, inGarbage, false)
  }._1

end part2

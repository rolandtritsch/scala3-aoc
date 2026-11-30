package aoc2017.day09

def part1(input: Input): Int =
  val chars = input.chars.map(_.value)
  chars.foldLeft((0, 0, false, false)) { case ((score, depth, inGarbage, cancelNext), c) =>
    if cancelNext then (score, depth, inGarbage, false)
    else if inGarbage then
      c match
        case '!' => (score, depth, inGarbage, true)
        case '>' => (score, depth, false, false)
        case _   => (score, depth, inGarbage, false)
    else
      c match
        case '{' =>
          val newDepth = depth + 1
          (score + newDepth, newDepth, inGarbage, false)
        case '}' => (score, depth - 1, inGarbage, false)
        case '<' => (score, depth, true, false)
        case _   => (score, depth, inGarbage, false)
  }._1

end part1

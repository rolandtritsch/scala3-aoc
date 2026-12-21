package aoc2021.day08

/** One of the seven signal wires of a seven-segment display. */
enum Segment:
  case A, B, C, D, E, F, G
end Segment

/** Parse a single signal letter (a through g) into a Segment. */
private[day08] def parseSegment(letter: Char): Option[Segment] = PartialFunction.condOpt(letter):
  case 'a' => Segment.A
  case 'b' => Segment.B
  case 'c' => Segment.C
  case 'd' => Segment.D
  case 'e' => Segment.E
  case 'f' => Segment.F
  case 'g' => Segment.G
end parseSegment

package aoc2020.day06

/** A single customs declaration question, restricted to 'a' through 'z'. */
opaque type Question = Char

private[day06] def questionValue(question: Question): Char = question

private[day06] def questionFromChar(symbol: Char): Option[Question] = Option
  .when(symbol >= 'a' && symbol <= 'z')(symbol)

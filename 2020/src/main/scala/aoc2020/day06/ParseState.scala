package aoc2020.day06

/** In-progress customs groups while parsing answer lines. */
private final case class ParseState(completed: Seq[Group], current: Seq[PersonAnswers])

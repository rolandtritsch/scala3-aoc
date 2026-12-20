package aoc2020.day02

/** A password policy: the letter and the inclusive occurrence range it allows. */
final case class Policy(range: CountRange, letter: Letter)

package aoc2020.day04

private final case class ParseState(passports: Seq[Passport], current: Map[PassportField, String])

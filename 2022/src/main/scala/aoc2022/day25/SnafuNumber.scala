package aoc2022.day25

/** A SNAFU number: its digits from the highest place to the ones place (at least one digit). */
final case class SnafuNumber(digits: Seq[SnafuDigit])
end SnafuNumber

/** The written form of a SNAFU number, most significant digit first. */
def render(number: SnafuNumber): String = number.digits.map(_.symbol).mkString
end render

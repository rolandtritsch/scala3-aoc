package aoc2024.day08

/** A single lowercase letter, uppercase letter, or digit antenna frequency. */
opaque type Frequency = Char

object Frequency:

  /** Validate a map character as an antenna frequency. */
  def fromChar(char: Char): Option[Frequency] =
    val isLower = char >= 'a' && char <= 'z'
    val isUpper = char >= 'A' && char <= 'Z'
    val isDigit = char >= '0' && char <= '9'
    Option.when(isLower || isUpper || isDigit)(char)

end Frequency

extension (frequency: Frequency) def char: Char = frequency

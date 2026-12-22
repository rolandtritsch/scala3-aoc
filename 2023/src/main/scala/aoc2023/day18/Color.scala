package aoc2023.day18

/** The trench edge paint colour; six lowercase hexadecimal digits after a leading '#'. */
opaque type Color = String

object Color:
  private val pattern = "#[0-9a-f]{6}".r

  /** Validate a colour token such as "#70c710", rejecting anything of another shape. */
  def parse(token: String): Option[Color] = Option.when(pattern.matches(token))(token)

  /** Decode the colour's part-2 instruction: last hex digit is a heading, the first five a
    * distance.
    */
  def decode(color: Color): Option[Dig] =
    for
      last <- color.digits.lastOption
      direction <- directionFromCode(last)
      distance <- hexValue(color.digits.dropRight(1))
    yield Dig(direction, distance)
  end decode

  /** Map the colour's direction digit to a heading: 0 right, 1 down, 2 left, 3 up. */
  private def directionFromCode(digit: Char): Option[Direction] =
    if digit == '0' then Some(Direction.Right)
    else if digit == '1' then Some(Direction.Down)
    else if digit == '2' then Some(Direction.Left)
    else Option.when(digit == '3')(Direction.Up)

  /** Convert five hexadecimal digits into their non-negative Long value. */
  private def hexValue(digits: String): Option[Long] = digits
    .foldLeft[Option[Long]](Some(0L)) { (acc, digit) =>
      for
        value <- acc
        nibble <- hexDigit(digit)
      yield value * 16 + nibble
    }
  end hexValue

  /** Map one lowercase hexadecimal digit to its value, rejecting anything else. */
  private def hexDigit(digit: Char): Option[Long] =
    if digit >= '0' && digit <= '9' then Some((digit - '0').toLong)
    else Option.when(digit >= 'a' && digit <= 'f')((digit - 'a' + 10).toLong)

  extension (color: Color)
    /** The six hexadecimal digits of the colour, without the leading '#'. */
    def digits: String = color.drop(1)

end Color

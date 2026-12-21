package aoc2023.day18

/** The trench edge paint colour; six lowercase hexadecimal digits after a leading '#'. */
opaque type Color = String

object Color:
  private val pattern = "#[0-9a-f]{6}".r

  /** Validate a colour token such as "#70c710", rejecting anything of another shape. */
  def parse(token: String): Option[Color] = Option.when(pattern.matches(token))(token)

  extension (color: Color)
    /** The six hexadecimal digits of the colour, without the leading '#'. */
    def digits: String = color.drop(1)

end Color

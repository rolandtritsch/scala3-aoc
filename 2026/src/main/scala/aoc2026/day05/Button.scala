package aoc2026.day05

/** One button on the fancy microwave keyboard. */
enum Button:
  /** Append the given digit text, replacing a displayed 0 instead of appending to it. */
  case Append(digits: String)

  /** Multiply the displayed value by a factor. */
  case Multiply(factor: Long)

  /** Divide the displayed value by a positive divisor, rounding down. */
  case Divide(divisor: Long)

  /** Replace every occurrence of one digit string with another in the displayed value. */
  case Replace(from: String, to: String)

  /** Replace the displayed value with the digits of its octal representation. */
  case Octal

  /** Remove the rightmost digit of the displayed value. */
  case Backspace
end Button

/** Interpret a digit string as a non-negative decimal number. */
def numberFromDigits(digits: String): Long = digits
  .foldLeft(0L)((value, character) => value * 10L + (character - '0').toLong)

/** Press one button on the microwave, transforming the displayed value. */
def press(button: Button, value: Long): Long = button match
  case Button.Append(digits) =>
    if value == 0L then numberFromDigits(digits) else numberFromDigits(s"$value$digits")
  case Button.Multiply(factor)  => value * factor
  case Button.Divide(divisor)   => value / divisor
  case Button.Replace(from, to) => numberFromDigits(value.toString.replace(from, to))
  case Button.Octal             => numberFromDigits(java.lang.Long.toOctalString(value))
  case Button.Backspace         => if value < 10L then 0L else value / 10L
end press

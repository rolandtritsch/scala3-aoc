package aoc2024.day21

enum NumericDigit(val value: Int):
  case Zero extends NumericDigit(0)
  case One extends NumericDigit(1)
  case Two extends NumericDigit(2)
  case Three extends NumericDigit(3)
  case Four extends NumericDigit(4)
  case Five extends NumericDigit(5)
  case Six extends NumericDigit(6)
  case Seven extends NumericDigit(7)
  case Eight extends NumericDigit(8)
  case Nine extends NumericDigit(9)
end NumericDigit

/** Translate one decimal character into its digit, or `None` when it is not 0-9. */
def digitOf(char: Char): Option[NumericDigit] = NumericDigit.values
  .find(digit => char >= '0' && char <= '9' && digit.value == char - '0')

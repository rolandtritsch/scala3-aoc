package aoc2022.day25

/** One SNAFU digit: its written symbol and the decimal value it contributes at any place. */
enum SnafuDigit(val symbol: Char, val value: Int):
  case DoubleMinus extends SnafuDigit('=', -2)
  case Minus extends SnafuDigit('-', -1)
  case Zero extends SnafuDigit('0', 0)
  case One extends SnafuDigit('1', 1)
  case Two extends SnafuDigit('2', 2)
end SnafuDigit

/** The SNAFU digit written as `symbol`, if the symbol is one of the five digits. */
def parseSnafuDigit(symbol: Char): Option[SnafuDigit] = symbol match
  case '=' => Some(SnafuDigit.DoubleMinus)
  case '-' => Some(SnafuDigit.Minus)
  case '0' => Some(SnafuDigit.Zero)
  case '1' => Some(SnafuDigit.One)
  case '2' => Some(SnafuDigit.Two)
  case _   => None
end parseSnafuDigit

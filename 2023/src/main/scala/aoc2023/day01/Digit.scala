package aoc2023.day01

/** A single decimal digit recovered from a calibration line. */
enum Digit(val value: Int):
  case Zero extends Digit(0)
  case One extends Digit(1)
  case Two extends Digit(2)
  case Three extends Digit(3)
  case Four extends Digit(4)
  case Five extends Digit(5)
  case Six extends Digit(6)
  case Seven extends Digit(7)
  case Eight extends Digit(8)
  case Nine extends Digit(9)
end Digit

private val digitByChar: Map[Char, Digit] = Map(
  '0' -> Digit.Zero,
  '1' -> Digit.One,
  '2' -> Digit.Two,
  '3' -> Digit.Three,
  '4' -> Digit.Four,
  '5' -> Digit.Five,
  '6' -> Digit.Six,
  '7' -> Digit.Seven,
  '8' -> Digit.Eight,
  '9' -> Digit.Nine,
)

/** Spelled-out digit words with their domain digits, in a stable order. */
private val digitWords: Seq[(String, Digit)] = Seq(
  "one" -> Digit.One,
  "two" -> Digit.Two,
  "three" -> Digit.Three,
  "four" -> Digit.Four,
  "five" -> Digit.Five,
  "six" -> Digit.Six,
  "seven" -> Digit.Seven,
  "eight" -> Digit.Eight,
  "nine" -> Digit.Nine,
)

/** Translate an ASCII digit character into its domain digit. */
def digitFromChar(char: Char): Option[Digit] = digitByChar.get(char)

/** The digit word starting at the given index of `text`, if any. */
def digitWordAt(text: String, index: Int): Option[Digit] = digitWords
  .collectFirst { case (word, digit) if text.startsWith(word, index) => digit }

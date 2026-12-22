package aoc2024.day21

/** Grid position of a directional-keypad button; the top-left cell is the gap. */
def directionalPosition(button: DirectionalButton): KeypadPosition = button match
  case DirectionalButton.Move(Direction.Up)    => KeypadPosition(0, 1)
  case DirectionalButton.Move(Direction.Down)  => KeypadPosition(1, 1)
  case DirectionalButton.Move(Direction.Left)  => KeypadPosition(1, 0)
  case DirectionalButton.Move(Direction.Right) => KeypadPosition(1, 2)
  case DirectionalButton.Activate              => KeypadPosition(0, 2)
end directionalPosition

/** Whether a grid position holds a directional-keypad button instead of the gap. */
def isDirectionalPosition(position: KeypadPosition): Boolean = position != KeypadPosition(0, 0) &&
  position.row >= 0 && position.row <= 1 && position.col >= 0 && position.col <= 2

/** Grid position of a numeric-keypad button; the bottom-left cell is the gap. */
def numericPosition(button: NumericButton): KeypadPosition = button match
  case NumericButton.Digit(digit) => digitPosition(digit)
  case NumericButton.Activate     => KeypadPosition(3, 2)

/** Grid position of each numeric digit button. */
private def digitPosition(digit: NumericDigit): KeypadPosition = digit match
  case NumericDigit.Seven => KeypadPosition(0, 0)
  case NumericDigit.Eight => KeypadPosition(0, 1)
  case NumericDigit.Nine  => KeypadPosition(0, 2)
  case NumericDigit.Four  => KeypadPosition(1, 0)
  case NumericDigit.Five  => KeypadPosition(1, 1)
  case NumericDigit.Six   => KeypadPosition(1, 2)
  case NumericDigit.One   => KeypadPosition(2, 0)
  case NumericDigit.Two   => KeypadPosition(2, 1)
  case NumericDigit.Three => KeypadPosition(2, 2)
  case NumericDigit.Zero  => KeypadPosition(3, 1)
end digitPosition

/** Whether a grid position holds a numeric-keypad button instead of the gap. */
def isNumericPosition(position: KeypadPosition): Boolean = position != KeypadPosition(3, 0) &&
  position.row >= 0 && position.row <= 3 && position.col >= 0 && position.col <= 2

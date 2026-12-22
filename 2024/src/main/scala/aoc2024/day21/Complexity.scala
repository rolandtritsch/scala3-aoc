package aoc2024.day21

/** Sum each code's complexity at `level` directional-keypad expansions above the door robot. */
def totalComplexity(codes: DoorCodes, level: Int): Long =
  val costs = directionalCosts(level)
  codes.codes.map(code => codeComplexity(code, costs)).sum

/** Complexity of one code: top-keypad presses times the digits' numeric value. */
private def codeComplexity(code: DoorCode, costs: DirectionalCosts): Long =
  pressesForCode(code, costs) * numericValue(code).toLong

/** Minimum presses on the top directional keypad to type one code. */
private def pressesForCode(code: DoorCode, costs: DirectionalCosts): Long = code.buttons
  .foldLeft((NumericButton.Activate, 0L)) { case ((previous, total), button) =>
    val step = numericMoves(previous, button).map(sequence => sequenceCost(sequence, costs)).min
    (button, total + step)
  }._2

/** Ignore leading zeroes when reading the code's numeric value. */
private def numericValue(code: DoorCode): Int = code.buttons
  .collect { case NumericButton.Digit(digit) => digit.value }
  .foldLeft(0)((value, digit) => value * 10 + digit)

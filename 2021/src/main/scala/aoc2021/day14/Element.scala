package aoc2021.day14

/** A single polymer element symbol, restricted to ASCII uppercase letters. */
opaque type Element = Char

private[day14] def parseElement(char: Char): Option[Element] = Option
  .when(char >= 'A' && char <= 'Z')(char)

private[day14] def elementValue(element: Element): Char = element

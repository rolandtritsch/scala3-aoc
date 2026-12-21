package aoc2023.day19

/** The four rating categories a part is evaluated on. */
enum Category:
  case X, M, A, S
end Category

private val categoryBySymbol: Map[Char, Category] =
  Map('x' -> Category.X, 'm' -> Category.M, 'a' -> Category.A, 's' -> Category.S)

/** Translate the single-letter category symbol from the input. */
def parseCategory(char: Char): Option[Category] = categoryBySymbol.get(char)

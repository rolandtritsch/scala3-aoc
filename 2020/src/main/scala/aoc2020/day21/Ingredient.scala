package aoc2020.day21

/** An ingredient name, as it appears in an ingredient list. */
opaque type Ingredient = String

private[day21] def ingredient(value: String): Ingredient = value

private[day21] def ingredientValue(value: Ingredient): String = value

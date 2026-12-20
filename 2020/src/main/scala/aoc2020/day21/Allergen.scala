package aoc2020.day21

/** An allergen name, as it appears in a parenthesized allergen list. */
opaque type Allergen = String

private[day21] def allergen(value: String): Allergen = value

private[day21] def allergenValue(value: Allergen): String = value

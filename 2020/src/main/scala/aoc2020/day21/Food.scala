package aoc2020.day21

/** One food: its ingredients and the allergens that were explicitly listed for it. */
final case class Food(ingredients: Seq[Ingredient], allergens: Seq[Allergen])

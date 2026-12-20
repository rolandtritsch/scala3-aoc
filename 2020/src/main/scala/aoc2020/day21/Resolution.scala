package aoc2020.day21

/** The result of assigning every allergen that uniqueness alone determines.
  *
  * `remaining` holds the allergens whose carrier is still ambiguous after eliminating ingredients
  * already assigned to another allergen.
  */
final case class Resolution(
    assigned: Map[Allergen, Ingredient],
    remaining: Map[Allergen, Set[Ingredient]],
)

package aoc2020.day21

/** Canonical dangerous-ingredient list: carriers ordered alphabetically by their allergen. */
def part2(input: Input): Option[String] = resolveAllergens(allergenCandidates(input)).collect {
  case resolution if resolution.remaining.isEmpty =>
    resolution.assigned.toSeq.map { case (allergen, ingredient) =>
      allergenValue(allergen) -> ingredientValue(ingredient)
    }.sortBy { case (allergenName, _) => allergenName }.map { case (_, ingredientName) =>
      ingredientName
    }.mkString(",")
}
end part2

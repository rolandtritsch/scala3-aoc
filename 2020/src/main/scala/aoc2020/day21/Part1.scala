package aoc2020.day21

/** Count occurrences of ingredients that cannot contain any listed allergen.
  *
  * `validate` guarantees `resolveAllergens` succeeds; the fallback to the raw candidate union only
  * keeps the function total in case it is called on unvalidated input.
  */
def part1(input: Input): Int =
  val candidates = allergenCandidates(input)
  val carriers = resolveAllergens(candidates).map(possibleCarrierIngredients)
    .getOrElse(candidates.values.flatten.toSet)
  input.foods.flatMap(_.ingredients).count(ingredient => !carriers.contains(ingredient))

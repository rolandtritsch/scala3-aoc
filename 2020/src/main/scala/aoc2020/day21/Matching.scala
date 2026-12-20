package aoc2020.day21

import aoc2020.util.AocError

/** Ingredients each allergen could still be in, intersecting across every food that lists it. */
def allergenCandidates(input: Input): Map[Allergen, Set[Ingredient]] =
  val entries = input.foods
    .flatMap(food => food.allergens.distinct.map(allergen => allergen -> food.ingredients.toSet))
  entries.groupMapReduce { case (allergen, _) => allergen } { case (_, ingredients) =>
    ingredients
  }(_.intersect(_))
end allergenCandidates

/** Repeatedly assign an allergen with a single candidate and remove that ingredient from others.
  *
  * Returns `None` if eliminating a newly assigned ingredient leaves another allergen without any
  * possible carrier.
  */
def resolveAllergens(candidates: Map[Allergen, Set[Ingredient]]): Option[Resolution] =
  @scala.annotation.tailrec
  def loop(
      assigned: Map[Allergen, Ingredient],
      remaining: Map[Allergen, Set[Ingredient]],
  ): Option[Resolution] =
    val singleton = remaining.keys.toSeq.sortBy(allergenValue)
      .find(allergen => remaining(allergen).size == 1)
    singleton match
      case None           => Some(Resolution(assigned, remaining))
      case Some(allergen) => remaining(allergen).headOption match
          case None             => None
          case Some(ingredient) =>
            val next = (remaining - allergen).map { case (other, possible) =>
              other -> (possible - ingredient)
            }
            if next.exists { case (_, possible) => possible.isEmpty } then None
            else loop(assigned.updated(allergen, ingredient), next)
  end loop

  if candidates.exists { case (_, possible) => possible.isEmpty } then None
  else loop(Map.empty, candidates)
end resolveAllergens

/** Ingredients that might carry at least one allergen under a consistent assignment. */
def possibleCarrierIngredients(resolution: Resolution): Set[Ingredient] =
  resolution.assigned.values.toSet ++ resolution.remaining.values.flatten

/** Validate that every listed allergen has at least one possible carrier in a consistent match. */
def validate(filename: String, input: Input): Either[AocError, Input] =
  val candidates = allergenCandidates(input)
  val impossible = candidates.toSeq.sortBy { case (allergen, _) => allergenValue(allergen) }
    .collectFirst { case (allergen, possible) if possible.isEmpty => allergenValue(allergen) }
  impossible match
    case Some(name) =>
      Left(AocError.ValidationError(s"$filename: allergen \"$name\" has no shared ingredient"))
    case None => resolveAllergens(candidates) match
        case None =>
          Left(AocError.ValidationError(s"$filename: allergens cannot be assigned uniquely"))
        case Some(_) => Right(input)
end validate

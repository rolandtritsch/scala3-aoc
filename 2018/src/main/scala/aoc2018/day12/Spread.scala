package aoc2018.day12

/** The five-pot windows that grow a plant in the next generation, drawn from a garden's notes. */
def spreadPatterns(garden: Garden): Set[Vector[Pot]] = garden.rules
  .collect { case Rule(pattern, Pot.Plant) => pattern.toVector }.toSet

/** Pot numbers that hold a plant in a row of pots, listed from pot zero rightward. */
def positions(pots: Seq[Pot]): Set[Int] = pots.zipWithIndex.collect { case (Pot.Plant, index) =>
  index
}.toSet

/** One generation of spread: the plant-bearing pots after applying the notes. */
def nextGeneration(plants: Set[Int], spreadPatterns: Set[Vector[Pot]]): Set[Int] =
  (plants.minOption, plants.maxOption) match
    case (Some(left), Some(right)) => (left - 2 to right + 2).iterator
        .filter(pot => spreadPatterns.contains(window(plants, pot))).toSet
    case _ => Set.empty

/** The five-pot window centered on `pot`. */
def window(plants: Set[Int], pot: Int): Vector[Pot] = (-2 to 2)
  .map(offset => if plants.contains(pot + offset) then Pot.Plant else Pot.Empty).toVector

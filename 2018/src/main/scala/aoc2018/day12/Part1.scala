package aoc2018.day12

/** Sum of the numbered pots that contain a plant after twenty generations of spread.
  *
  * Each generation grows or empties every pot within two steps of the current leftmost and
  * rightmost plants. A pot grows a plant exactly when its five-pot window is a spread pattern; any
  * other window leaves the pot empty.
  */
def part1(garden: Garden): Int =
  val spreadPatterns = garden.rules.collect { case Rule(pattern, Pot.Plant) => pattern.toVector }
    .toSet
  val start = positions(garden.initial)
  val after = (1 to 20).foldLeft(start)((plants, _) => nextGeneration(plants, spreadPatterns))
  after.sum
end part1

/** Pot numbers that hold a plant in the initial row. */
private def positions(pots: Seq[Pot]): Set[Int] = pots.zipWithIndex
  .collect { case (Pot.Plant, index) => index }.toSet

/** One generation of spread: the plant-bearing pots after applying the notes. */
private def nextGeneration(plants: Set[Int], spreadPatterns: Set[Vector[Pot]]): Set[Int] =
  (plants.minOption, plants.maxOption) match
    case (Some(left), Some(right)) => (left - 2 to right + 2).iterator
        .filter(pot => spreadPatterns.contains(window(plants, pot))).toSet
    case _ => Set.empty

/** The five-pot window centered on `pot`. */
private def window(plants: Set[Int], pot: Int): Vector[Pot] = (-2 to 2)
  .map(offset => if plants.contains(pot + offset) then Pot.Plant else Pot.Empty).toVector

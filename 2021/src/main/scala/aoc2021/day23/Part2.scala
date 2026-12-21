package aoc2021.day23

import aoc2021.util.AocError

/** The two amphipod rows revealed by unfolding the diagram, paired per room left to right.
  *
  * On the unfolded diagram they appear between the first and second amphipod rows as `#D#C#B#A#`
  * followed by `#D#B#A#C#`.
  */
private val revealedOccupants: Seq[(Species, Species)] = Seq(
  (Species.Desert, Species.Desert),
  (Species.Copper, Species.Bronze),
  (Species.Bronze, Species.Amber),
  (Species.Amber, Species.Copper),
)

/** Unfold a two-slot burrow into the four-slot burrow of part 2. */
private def unfold(input: Input): Either[AocError, Input] =
  if input.rooms.length != roomCount then
    Left(AocError.ValidationError("Day23 part2: expected four side rooms"))
  else
    input.rooms.zip(revealedOccupants).foldLeft[Either[AocError, Seq[Room]]](Right(Vector.empty)) {
      case (accumulated, (room, (upper, lower))) =>
        for
          rooms <- accumulated
          unfolded <- (room.occupants match
            case Seq(top, bottom) => Right(Room(Seq(top, Some(upper), Some(lower), bottom)))
            case _ => Left(AocError.ValidationError("Day23 part2: expected two slots per room"))
          )
        yield rooms :+ unfolded
    }.map(Input(_))
end unfold

/** Find the least energy to organize the amphipods in the unfolded four-slot burrow. */
def part2(input: Input): Either[AocError, Long] =
  for
    unfolded <- unfold(input)
    energy <- minimumEnergy(unfolded)
  yield energy

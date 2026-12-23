package aoc2026.day12

import aoc2026.util.AocError

/** Compute the fewest steps across the workshop after the requested recursive expansions. */
def solveShortestPath(schematic: Schematic, expansions: Int): Either[AocError, Long] =
  for
    _ <-
      if schematic.rooms.contains('T') then Right(())
      else Left(AocError.ValidationError("schematic has no root room 'T'"))
    _ <-
      if expansions >= 0 then Right(())
      else Left(AocError.ValidationError(s"expansions must not be negative: $expansions"))
    initial = schematic.rooms.map { case (name, room) =>
      name -> initialRegion(room, schematic.gridSize)
    }
    regions <- expandLevels(schematic, expansions + 1, initial)
    rootRegion <- regions.get('T')
      .toRight(AocError.ValidationError("expanded schematic has no root room 'T'"))
    answer <- shortestLeftToRight(rootRegion)
      .toRight(AocError.ValidationError("no path from the leftmost to the rightmost column"))
  yield answer
end solveShortestPath

/** Compose every room type one level further, `steps` times starting from level zero. */
private def expandLevels(
    schematic: Schematic,
    steps: Int,
    initial: Map[Char, Region],
): Either[AocError, Map[Char, Region]] =
  val started: Either[AocError, (Long, Map[Char, Region])] = Right((1L, initial))
  (0 until steps).foldLeft(started) { case (acc, _) =>
    acc.flatMap { case (childSize, regions) =>
      composeAll(schematic.rooms, regions, childSize)
        .map(next => (childSize * schematic.gridSize.toLong, next))
    }
  }.map(_._2)
end expandLevels

/** Compose all room types at one level, in a deterministic room-name order. */
private def composeAll(
    rooms: Map[Char, Room],
    childRegions: Map[Char, Region],
    childSize: Long,
): Either[AocError, Map[Char, Region]] = rooms.toSeq.sortBy { case (name, _) => name }
  .foldLeft[Either[AocError, Map[Char, Region]]](Right(Map.empty)) { case (acc, (name, room)) =>
    acc.flatMap { built =>
      compose(room, childRegions, childSize).map(region => built.updated(name, region))
    }
  }
end composeAll

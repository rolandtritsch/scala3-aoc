package aoc2018.day15

import aoc2018.util.AocError

/** The cave battlefield: impassable walls plus the fighters still standing. */
final case class Cave(walls: Set[Pos], fighters: Seq[Fighter])

private val initialHitPoints = 200

/** Parse a cave map of `#` walls, `.` open cavern, and `G`/`E` starting positions.
  *
  * Fighters are assigned ids in reading order and start the battle at full hit points. The map must
  * be rectangular, contain only the four recognised cells, and include at least one fighter of each
  * faction.
  */
def parse(filename: String, input: String): Either[AocError, Cave] =
  val rows = input.linesIterator.toSeq
  if rows.isEmpty then Left(AocError.ParseError(filename, "expected a cave map"))
  else if rows.exists(_.length != rows.head.length) then
    Left(AocError.ParseError(filename, "expected a rectangular cave map"))
  else
    val cells =
      for
        (line, row) <- rows.zipWithIndex
        (char, col) <- line.zipWithIndex
      yield (char, Pos(row, col))
    cells.find((char, _) => !recognisedCell(char)) match
      case Some((char, pos)) =>
        Left(AocError.ParseError(filename, s"line ${pos.row + 1}: unknown cell '$char'"))
      case None =>
        val walls = cells.collect { case ('#', pos) => pos }.toSet
        val spawns = cells.collect {
          case ('G', pos) => (Faction.Goblin, pos)
          case ('E', pos) => (Faction.Elf, pos)
        }
        if spawns.exists((faction, _) => faction == Faction.Elf) &&
          spawns.exists((faction, _) => faction == Faction.Goblin)
        then
          Right(Cave(
            walls,
            spawns.zipWithIndex
              .map { case ((faction, pos), id) => Fighter(id, faction, initialHitPoints, pos) },
          ))
        else Left(AocError.ParseError(filename, "expected at least one Elf and one Goblin"))
end parse

private def recognisedCell(char: Char): Boolean = char == '#' || char == '.' || char == 'G' ||
  char == 'E'

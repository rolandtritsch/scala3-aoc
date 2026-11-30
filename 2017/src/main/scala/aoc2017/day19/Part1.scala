package aoc2017.day19

import scala.annotation.tailrec

/** The letters the packet collects, in order, while following the routing diagram. */
def part1(input: Input): String =
  walk(input, Position(0, entryColumn(input)), Direction.Down, List.empty)

def entryColumn(input: Input): Int = input.rows.head.indexWhere(_ != Cell.Empty)

@tailrec
def walk(input: Input, pos: Position, dir: Direction, letters: List[Char]): String = input
  .cellAt(pos) match
  case Some(Cell.Letter(name)) => walk(input, pos.step(dir), dir, name :: letters)
  case Some(Cell.Turn)         =>
    val next = turn(input, pos, dir)
    walk(input, pos.step(next), next, letters)
  case Some(Cell.Vertical | Cell.Horizontal) => walk(input, pos.step(dir), dir, letters)
  case _                                     => letters.reverse.mkString
end walk

def turn(input: Input, pos: Position, dir: Direction): Direction = dir.turns
  .collectFirst { case d if isPath(input.cellAt(pos.step(d))) => d }.getOrElse(dir)

def isPath(cell: Option[Cell]): Boolean = cell.exists(_ != Cell.Empty)

package aoc2022.day17

private val width = 7
private val leftMargin = 2
private val spawnClearance = 3

private val rockCycle =
  Seq(RockShape.Horizontal, RockShape.Plus, RockShape.Corner, RockShape.Vertical, RockShape.Square)

/** Simulate `rockCount` falling rocks and return the resulting tower height. */
def heightAfter(jets: Seq[Jet], rockCount: Int): Int =
  dropRocks(jets, Tower(Set.empty, 0, 0), 0, rockCount).height

@scala.annotation.tailrec
private def dropRocks(jets: Seq[Jet], tower: Tower, rockNumber: Int, rockCount: Int): Tower =
  if rockNumber >= rockCount then tower
  else
    val shape = rockCycle(rockNumber % rockCycle.size)
    val cells = shapeCells(shape)
      .map(cell => Cell(cell.x + leftMargin, cell.y + tower.height + spawnClearance))
    dropRocks(jets, dropRock(jets, tower, cells), rockNumber + 1, rockCount)
end dropRocks

@scala.annotation.tailrec
private def dropRock(jets: Seq[Jet], tower: Tower, rock: Seq[Cell]): Tower =
  val jet = jets(tower.nextJet % jets.size)
  val pushed = push(rock, jet, tower.filled)
  val nextJet = tower.nextJet + 1
  val fallen = pushed.map(cell => cell.copy(y = cell.y - 1))
  if isClear(fallen, tower.filled) then dropRock(jets, tower.copy(nextJet = nextJet), fallen)
  else
    val newHeight = math.max(tower.height, pushed.map(_.y).max + 1)
    tower.copy(filled = tower.filled ++ pushed, height = newHeight, nextJet = nextJet)
end dropRock

private def push(rock: Seq[Cell], jet: Jet, filled: Set[Cell]): Seq[Cell] =
  val delta = jet match
    case Jet.PushLeft  => -1
    case Jet.PushRight => 1
  val moved = rock.map(cell => cell.copy(x = cell.x + delta))
  if isClear(moved, filled) then moved else rock
end push

private def isClear(rock: Seq[Cell], filled: Set[Cell]): Boolean = rock
  .forall(cell => cell.x >= 0 && cell.x < width && cell.y >= 0 && !filled.contains(cell))

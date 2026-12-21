package aoc2022.day17

private val width = 7
private val leftMargin = 2
private val spawnClearance = 3

/** The fixed order in which the five rock shapes repeat. */
val rockCycle: Seq[RockShape] =
  Seq(RockShape.Horizontal, RockShape.Plus, RockShape.Corner, RockShape.Vertical, RockShape.Square)

/** Simulate `rockCount` falling rocks and return the resulting tower height. */
def heightAfter(jets: Seq[Jet], rockCount: Int): Int =
  dropRocks(jets, Tower(Vector.empty, 0), 0, rockCount).rows.length

@scala.annotation.tailrec
private def dropRocks(jets: Seq[Jet], tower: Tower, rockNumber: Int, rockCount: Int): Tower =
  if rockNumber >= rockCount then tower
  else dropRocks(jets, dropNextRock(jets, tower, rockNumber.toLong), rockNumber + 1, rockCount)

/** Drop the rock at `rockIndex` of the repeating shape cycle onto `tower`. */
def dropNextRock(jets: Seq[Jet], tower: Tower, rockIndex: Long): Tower =
  val shape = rockCycle((rockIndex % rockCycle.size).toInt)
  val cells = shapeCells(shape)
    .map(cell => Cell(cell.x + leftMargin, cell.y + tower.rows.length + spawnClearance))
  dropRock(jets, tower, cells)

@scala.annotation.tailrec
private def dropRock(jets: Seq[Jet], tower: Tower, rock: Seq[Cell]): Tower =
  val jet = jets((tower.nextJet % jets.size).toInt)
  val pushed = push(rock, jet, tower)
  val nextJet = tower.nextJet + 1
  val fallen = pushed.map(cell => cell.copy(y = cell.y - 1))
  if isClear(fallen, tower) then dropRock(jets, tower.copy(nextJet = nextJet), fallen)
  else addRock(tower.copy(nextJet = nextJet), pushed)
end dropRock

private def push(rock: Seq[Cell], jet: Jet, tower: Tower): Seq[Cell] =
  val delta = jet match
    case Jet.PushLeft  => -1
    case Jet.PushRight => 1
  val moved = rock.map(cell => cell.copy(x = cell.x + delta))
  if isClear(moved, tower) then moved else rock
end push

private def isClear(rock: Seq[Cell], tower: Tower): Boolean = rock
  .forall(cell => cell.x >= 0 && cell.x < width && cell.y >= 0 && !isFilled(tower, cell))

private def isFilled(tower: Tower, cell: Cell): Boolean = cell.y < tower.rows.length &&
  ((tower.rows(cell.y) >> cell.x) & 1) != 0

/** Settle `rock` onto `tower`, extending the tower's rows up to the rock's highest cell. */
private def addRock(tower: Tower, rock: Seq[Cell]): Tower =
  val height = tower.rows.length.max(rock.map(_.y).max + 1)
  val extended = tower.rows ++ Vector.fill(height - tower.rows.length)(0)
  val rows = rock.foldLeft(extended):
    case (acc, cell) => acc.updated(cell.y, acc(cell.y) | (1 << cell.x))
  tower.copy(rows = rows)
end addRock

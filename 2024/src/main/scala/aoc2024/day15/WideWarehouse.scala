package aoc2024.day15

/** A wide warehouse: every box spans two adjacent cells and is identified by its left cell. */
final case class WideWarehouse(
    width: Int,
    height: Int,
    walls: Set[Position],
    boxes: Set[Position],
    robot: Position,
)

/** Expand a warehouse to twice its width, mapping each tile to its wide counterpart. */
def widen(warehouse: Warehouse): WideWarehouse = WideWarehouse(
  width = warehouse.width * 2,
  height = warehouse.height,
  walls = warehouse.walls.flatMap(wideCells),
  boxes = warehouse.boxes.map(cell => Position(cell.row, cell.col * 2)),
  robot = Position(warehouse.robot.row, warehouse.robot.col * 2),
)
end widen

/** The two wide cells a tile at `source` covers: its left half and its right half. */
private def wideCells(source: Position): Seq[Position] =
  Seq(Position(source.row, source.col * 2), Position(source.row, source.col * 2 + 1))

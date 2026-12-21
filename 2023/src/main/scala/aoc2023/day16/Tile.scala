package aoc2023.day16

enum Tile:
  case Empty
  case MirrorSlash
  case MirrorBackslash
  case VerticalSplitter
  case HorizontalSplitter
end Tile

/** The outgoing directions after a beam enters the tile heading `incoming`. */
def outgoingDirections(tile: Tile, incoming: Direction): Seq[Direction] = tile match
  case Tile.Empty       => Seq(incoming)
  case Tile.MirrorSlash => Seq(
      incoming match
        case Direction.Up    => Direction.Right
        case Direction.Right => Direction.Up
        case Direction.Down  => Direction.Left
        case Direction.Left  => Direction.Down
    )
  case Tile.MirrorBackslash => Seq(
      incoming match
        case Direction.Up    => Direction.Left
        case Direction.Left  => Direction.Up
        case Direction.Down  => Direction.Right
        case Direction.Right => Direction.Down
    )
  case Tile.VerticalSplitter => incoming match
      case Direction.Up | Direction.Down    => Seq(incoming)
      case Direction.Left | Direction.Right => Seq(Direction.Up, Direction.Down)
  case Tile.HorizontalSplitter => incoming match
      case Direction.Left | Direction.Right => Seq(incoming)
      case Direction.Up | Direction.Down    => Seq(Direction.Left, Direction.Right)
end outgoingDirections

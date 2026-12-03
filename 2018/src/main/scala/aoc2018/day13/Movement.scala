package aoc2018.day13

/** Move a cart one step along the fixed track.
  *
  * The cart advances one square in its facing direction, then adjusts that facing according to the
  * piece of track it has moved onto: straight pieces leave it unchanged, curves turn it by ninety
  * degrees, and an intersection turns it according to its per-cart intersection counter (left,
  * straight, right, repeating).
  */
def moveCart(cart: Cart, tracks: Map[Pos, Track]): Cart =
  val nextPos = stepPos(cart.pos, cart.facing)
  tracks.get(nextPos) match
    case None                     => cart.copy(pos = nextPos)
    case Some(Track.Intersection) =>
      val newFacing = (cart.intersectionCount % 3) match
        case 0 => turnLeft(cart.facing)
        case 1 => cart.facing
        case 2 => turnRight(cart.facing)
      cart.copy(pos = nextPos, facing = newFacing, intersectionCount = cart.intersectionCount + 1)
    case Some(Track.CurveSlash)     => cart.copy(pos = nextPos, facing = curveSlash(cart.facing))
    case Some(Track.CurveBackslash) => cart
        .copy(pos = nextPos, facing = curveBackslash(cart.facing))
    case Some(Track.Horizontal | Track.Vertical) => cart.copy(pos = nextPos)
end moveCart

/** The square one step ahead of `pos` in the given facing. */
def stepPos(pos: Pos, facing: Direction): Pos = facing match
  case Direction.Up    => Pos(pos.x, pos.y - 1)
  case Direction.Down  => Pos(pos.x, pos.y + 1)
  case Direction.Left  => Pos(pos.x - 1, pos.y)
  case Direction.Right => Pos(pos.x + 1, pos.y)

/** Rotate a facing ninety degrees counter-clockwise. */
def turnLeft(facing: Direction): Direction = facing match
  case Direction.Up    => Direction.Left
  case Direction.Left  => Direction.Down
  case Direction.Down  => Direction.Right
  case Direction.Right => Direction.Up

/** Rotate a facing ninety degrees clockwise. */
def turnRight(facing: Direction): Direction = facing match
  case Direction.Up    => Direction.Right
  case Direction.Right => Direction.Down
  case Direction.Down  => Direction.Left
  case Direction.Left  => Direction.Up

/** The facing after moving onto a `/` curve (clockwise↔up, down↔left). */
def curveSlash(facing: Direction): Direction = facing match
  case Direction.Up    => Direction.Right
  case Direction.Right => Direction.Up
  case Direction.Down  => Direction.Left
  case Direction.Left  => Direction.Down

/** The facing after moving onto a `\` curve (up↔left, down↔right). */
def curveBackslash(facing: Direction): Direction = facing match
  case Direction.Up    => Direction.Left
  case Direction.Left  => Direction.Up
  case Direction.Down  => Direction.Right
  case Direction.Right => Direction.Down

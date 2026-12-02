package aoc2017.day22

/** The compass direction the virus carrier is facing. */
enum Direction:
  case Up, Down, Left, Right

  /** The direction after turning to the carrier's left, in place. */
  def turnLeft: Direction = this match
    case Up    => Left
    case Left  => Down
    case Down  => Right
    case Right => Up

  /** The direction after turning to the carrier's right, in place. */
  def turnRight: Direction = this match
    case Up    => Right
    case Right => Down
    case Down  => Left
    case Left  => Up

  /** The opposite direction, reached by reversing course in place. */
  def reverse: Direction = this match
    case Up    => Down
    case Down  => Up
    case Left  => Right
    case Right => Left

  def dRow: Int = this match
    case Up   => -1
    case Down => 1
    case _    => 0

  def dCol: Int = this match
    case Left  => -1
    case Right => 1
    case _     => 0

end Direction

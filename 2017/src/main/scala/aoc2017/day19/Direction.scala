package aoc2017.day19

enum Direction:
  case Up, Down, Left, Right

  def dRow: Int = this match
    case Up           => -1
    case Down         => 1
    case Left | Right => 0

  def dCol: Int = this match
    case Left      => -1
    case Right     => 1
    case Up | Down => 0

  def turns: Seq[Direction] = this match
    case Up | Down    => Seq(Left, Right)
    case Left | Right => Seq(Up, Down)

end Direction

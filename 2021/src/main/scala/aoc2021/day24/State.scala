package aoc2021.day24

/** The values held by the ALU's four registers, at one point in a program.
  *
  * The register type is generic so the same record serves the concrete machine (`State[Long]`) and
  * the symbolic one (`State[Affine]`) that analyses a block.
  */
final case class State[A](w: A, x: A, y: A, z: A):

  /** The value currently held by `reg`. */
  def read(reg: Reg): A = reg match
    case Reg.W => w
    case Reg.X => x
    case Reg.Y => y
    case Reg.Z => z

  /** A copy of this state with `reg` holding `value`. */
  def write(reg: Reg, value: A): State[A] = reg match
    case Reg.W => copy(w = value)
    case Reg.X => copy(x = value)
    case Reg.Y => copy(y = value)
    case Reg.Z => copy(z = value)

end State

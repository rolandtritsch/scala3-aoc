package aoc2021.day24

import scala.annotation.tailrec

import aoc2021.util.AocError

/** The outgoing `z` of a block. When the incoming `z` is `modulus * q + residue`, the block leaves
  * `alpha * q + beta`; a positive `alpha` makes that map invertible for the search.
  */
final case class Transition(alpha: Long, beta: Long)
end Transition

/** A register value during a block's symbolic analysis: its affine form in `q`, or None while the
  * value is poisoned by depending on a register the block never initialized.
  *
  * A block inherits only `z` from earlier blocks, so its other registers start poisoned. Poison
  * spreads through every instruction that reads it, except that multiplying by zero makes the
  * result a known zero again; a program whose outgoing `z` is still poisoned is not analysable.
  */
private type Symbolic = Option[Affine]

/** The largest block modulus the analysis will enumerate residues for. */
private val maximumModulus: Long = 1000000L

/** The least common multiple of the literal divisors a block's `div`/`mod` instructions use.
  *
  * Decomposing the incoming `z` by this modulus is what keeps a block's registers affine in the
  * unknown quotient. A block that divides by no literal has modulus 1.
  */
def blockModulus(block: Block): Either[AocError, Long] = block.instructions
  .foldLeft[Either[AocError, Long]](Right(1L)) { (result, instr) =>
    result.flatMap(current => combineModulus(current, literalDivisor(instr)))
  }

/** Run `block` symbolically on one `digit` for an incoming `z` of `modulus * q + residue`.
  *
  * Returns the affine map from the unknown quotient `q` to the block's outgoing `z`.
  */
def blockTransition(
    block: Block,
    digit: Long,
    residue: Long,
    modulus: Long,
): Either[AocError, Transition] =
  val initial = State[Symbolic](None, None, None, Some(Affine(modulus, residue)))
  block.instructions.foldLeft[Either[AocError, State[Symbolic]]](Right(initial)) { (result, instr) =>
    result.flatMap(state => symbolicStep(instr, state, digit))
  }.flatMap(state =>
    state.z.toRight(AocError.ValidationError(
      "block's outgoing z depends on a register the block never set"
    ))
  ).map(affine => Transition(affine.slope, affine.offset))
end blockTransition

private def symbolicStep(
    instr: Instr,
    state: State[Symbolic],
    digit: Long,
): Either[AocError, State[Symbolic]] = instr match
  case Instr.Input(target)        => Right(state.write(target, Some(Affine(0L, digit))))
  case Instr.Add(target, operand) =>
    Right(state.write(target, symbolicSum(state.read(target), symbolicOperand(state, operand))))
  case Instr.Mul(target, operand) =>
    symbolicProduct(state.read(target), symbolicOperand(state, operand))
      .toRight(AocError.ValidationError("block multiplies two values that depend on z's quotient"))
      .map(value => state.write(target, Some(value)))
  case Instr.Div(target, operand) =>
    symbolicDivide(state.read(target), symbolicOperand(state, operand))
      .toRight(AocError.ValidationError("block divides a value that is not affine in z's quotient"))
      .map(value => state.write(target, Some(value)))
  case Instr.Mod(target, operand) =>
    symbolicRemainder(state.read(target), symbolicOperand(state, operand))
      .toRight(AocError.ValidationError("block takes a remainder that depends on z's quotient"))
      .map(value => state.write(target, Some(value)))
  case Instr.Eql(target, operand) =>
    symbolicEqual(state.read(target), symbolicOperand(state, operand))
      .toRight(AocError.ValidationError("block compares a value that depends on z's quotient"))
      .map(value => state.write(target, Some(value)))
end symbolicStep

private def symbolicOperand(state: State[Symbolic], operand: Operand): Symbolic = operand match
  case Operand.Variable(reg)  => state.read(reg)
  case Operand.Literal(value) => Some(Affine(0L, value))

private def symbolicSum(left: Symbolic, right: Symbolic): Symbolic =
  for
    a <- left
    b <- right
  yield a.plus(b)

private def symbolicProduct(left: Symbolic, right: Symbolic): Symbolic = (left, right) match
  case (Some(a), Some(b)) => a.times(b)
  case _                  => Option.when(isZero(left) || isZero(right))(Affine(0L, 0L))

private def symbolicDivide(dividend: Symbolic, divisor: Symbolic): Symbolic =
  for
    a <- dividend
    b <- divisor
    quotient <- a.truncatedDiv(b)
  yield quotient
end symbolicDivide

private def symbolicRemainder(dividend: Symbolic, divisor: Symbolic): Symbolic =
  for
    a <- dividend
    b <- divisor
    remainder <- a.modulo(b)
  yield remainder
end symbolicRemainder

private def symbolicEqual(left: Symbolic, right: Symbolic): Symbolic =
  for
    a <- left
    b <- right
    result <- a.eql(b)
  yield result
end symbolicEqual

private def isZero(value: Symbolic): Boolean = value.contains(Affine(0L, 0L))

/** The literal divisor of a `div`/`mod` instruction, when it has one. */
private def literalDivisor(instr: Instr): Option[Long] = instr match
  case Instr.Div(_, Operand.Literal(value)) => Option(math.abs(value))
  case Instr.Mod(_, Operand.Literal(value)) => Option(math.abs(value))
  case _                                    => None

private def combineModulus(current: Long, divisor: Option[Long]): Either[AocError, Long] =
  divisor match
    case None     => Right(current)
    case Some(0L) => Left(AocError.ValidationError("div or mod with a zero divisor is not allowed"))
    case Some(value) =>
      val factor = value / gcd(current, value)
      if factor == 0 || current > maximumModulus / factor then
        Left(AocError.ValidationError(s"block divisor lcm exceeds $maximumModulus"))
      else Right(current * factor)
end combineModulus

@tailrec
private def gcd(a: Long, b: Long): Long = if b == 0 then a else gcd(b, a % b)

package aoc2017.day23

import aoc2017.util.AocError

/** An instruction operand: either a named register or an integer literal.
  *
  * Registers are addressed by a single lowercase letter and each holds one integer.
  */
enum Value:
  case Register(name: Char)
  case Literal(value: Long)
end Value

object Value:
  private val registerName = "^([a-z])$".r

  /** Parse a single operand token into a register or a literal. */
  def parse(filename: String, token: String): Either[AocError, Value] = token match
    case registerName(name) => Right(Value.Register(name.charAt(0)))
    case _                  => token.toLongOption.map(Value.Literal.apply)
        .toRight(AocError.ParseError(filename, s"invalid operand: $token"))

end Value

package aoc2022.day21

import aoc2022.util.AocError

/** The four arithmetic operations a waiting monkey can perform. */
enum Operation:
  case Add, Subtract, Multiply, Divide
end Operation

/** Parse one arithmetic operator symbol into an operation. */
private[day21] def parseOperation(
    filename: String,
    lineNumber: Int,
    raw: String,
): Either[AocError, Operation] = raw match
  case "+"   => Right(Operation.Add)
  case "-"   => Right(Operation.Subtract)
  case "*"   => Right(Operation.Multiply)
  case "/"   => Right(Operation.Divide)
  case other => Left(AocError.ParseError(filename, s"line $lineNumber: unknown operator '$other'"))
end parseOperation

/** Apply an operation to two yelled numbers, failing on division by zero. */
private[day21] def applyOperation(
    operation: Operation,
    left: BigInt,
    right: BigInt,
): Either[AocError, BigInt] = operation match
  case Operation.Add      => Right(left + right)
  case Operation.Subtract => Right(left - right)
  case Operation.Multiply => Right(left * right)
  case Operation.Divide   =>
    if right == 0 then Left(AocError.ValidationError("division by zero")) else Right(left / right)
end applyOperation

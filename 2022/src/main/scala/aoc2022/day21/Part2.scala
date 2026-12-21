package aoc2022.day21

import scala.annotation.tailrec

import aoc2022.util.AocError

/** Solve for the number `humn` must yell so `root`'s equality check on its two monkeys passes.
  *
  * Everything that does not depend on `humn` resolves to a known number; the remaining path from
  * `root` down to `humn` is then walked backwards, inverting each operation to recover the value
  * its unknown operand must have had.
  */
def part2(input: Input): Either[AocError, BigInt] =
  if !input.monkeys.contains(humnName) then
    Left(AocError.ValidationError("missing humn monkey job"))
  else
    val withoutHumn = input.monkeys - humnName
    for
      dependencies <- rootDependencies(input.monkeys)
      values <- resolveValues(withoutHumn, yelledValues(withoutHumn))
      answer <- solveForHumn(input.monkeys, values, dependencies)
    yield answer
end part2

/** The two monkeys whose numbers `root` compares; its operation is now the equality check itself.
  */
private def rootDependencies(
    monkeys: Map[MonkeyName, Job]
): Either[AocError, (MonkeyName, MonkeyName)] = monkeys.get(rootName) match
  case Some(Job.Wait(_, left, right)) => Right((left, right))
  case Some(Job.Yell(_))              =>
    Left(AocError.ValidationError("root yells a number instead of comparing two monkeys"))
  case None => Left(AocError.ValidationError("missing root monkey job"))
end rootDependencies

/** Require exactly one of `root`'s monkeys to depend on `humn`, then solve down that branch. */
private def solveForHumn(
    monkeys: Map[MonkeyName, Job],
    values: Map[MonkeyName, BigInt],
    dependencies: (MonkeyName, MonkeyName),
): Either[AocError, BigInt] =
  val (left, right) = dependencies
  (values.get(left), values.get(right)) match
    case (Some(leftValue), None) => unknownPath(monkeys, values, right, Nil)
        .flatMap(steps => invertPath(steps, leftValue))
    case (None, Some(rightValue)) => unknownPath(monkeys, values, left, Nil)
        .flatMap(steps => invertPath(steps, rightValue))
    case (Some(_), Some(_)) => Left(AocError.ValidationError("humn does not reach root"))
    case (None, None)       => Left(AocError.ValidationError("humn reaches both monkeys of root"))
end solveForHumn

/** Collect the operations from `name` down to `humn`, already ordered from `root` towards `humn`.
  *
  * Tail recursive because only one branch stays unknown: the sibling value at every step is already
  * in the resolved map. The `reversed` list is prepended to and flipped at `humn`.
  */
@tailrec
private def unknownPath(
    monkeys: Map[MonkeyName, Job],
    values: Map[MonkeyName, BigInt],
    name: MonkeyName,
    reversed: List[Step],
): Either[AocError, List[Step]] =
  if name == humnName then Right(reversed.reverse)
  else
    monkeys.get(name) match
      case None              => Left(AocError.ValidationError(s"missing monkey ${nameValue(name)}"))
      case Some(Job.Yell(_)) =>
        Left(AocError.ValidationError(s"monkey ${nameValue(name)} yells a fixed number"))
      case Some(Job.Wait(operation, left, right)) => (values.get(left), values.get(right)) match
          case (Some(leftValue), None) =>
            unknownPath(monkeys, values, right, Step.UnknownRight(operation, leftValue) :: reversed)
          case (None, Some(rightValue)) =>
            unknownPath(monkeys, values, left, Step.UnknownLeft(operation, rightValue) :: reversed)
          case (Some(_), Some(_)) =>
            Left(AocError.ValidationError(s"monkey ${nameValue(name)} does not depend on humn"))
          case (None, None) =>
            Left(AocError.ValidationError(s"monkey ${nameValue(name)} depends on humn twice"))
end unknownPath

/** Invert every collected operation in order, starting from the value `root` must match. */
private def invertPath(steps: List[Step], target: BigInt): Either[AocError, BigInt] = steps
  .foldLeft[Either[AocError, BigInt]](Right(target)) { (result, step) =>
    result.flatMap(current => invertStep(step, current))
  }

private def invertStep(step: Step, target: BigInt): Either[AocError, BigInt] = step match
  case Step.UnknownRight(operation, knownLeft) => invertRight(operation, knownLeft, target)
  case Step.UnknownLeft(operation, knownRight) => invertLeft(operation, knownRight, target)

/** Solve `unknown op rightValue = target` for the left operand. */
private def invertLeft(
    operation: Operation,
    rightValue: BigInt,
    target: BigInt,
): Either[AocError, BigInt] = operation match
  case Operation.Add      => Right(target - rightValue)
  case Operation.Subtract => Right(target + rightValue)
  case Operation.Multiply => divideExactly(target, rightValue)
  case Operation.Divide   => Right(target * rightValue)
end invertLeft

/** Solve `leftValue op unknown = target` for the right operand. */
private def invertRight(
    operation: Operation,
    leftValue: BigInt,
    target: BigInt,
): Either[AocError, BigInt] = operation match
  case Operation.Add      => Right(target - leftValue)
  case Operation.Subtract => Right(leftValue - target)
  case Operation.Multiply => divideExactly(target, leftValue)
  case Operation.Divide   => divideExactly(leftValue, target)
end invertRight

/** Invert a product or quotient, failing when the operand did not divide the target evenly. */
private def divideExactly(numerator: BigInt, denominator: BigInt): Either[AocError, BigInt] =
  if denominator == 0 then Left(AocError.ValidationError("division by zero while solving humn"))
  else if numerator % denominator != 0 then
    Left(
      AocError
        .ValidationError(s"${numerator} is not divisible by ${denominator} while solving humn")
    )
  else Right(numerator / denominator)
end divideExactly

package aoc2022.day21

import scala.annotation.tailrec

import aoc2022.util.AocError

/** Evaluate every monkey job into its yelled number.
  *
  * Uses an immutable `Map` of resolved values so dependency lookup is O(1) and each monkey is
  * evaluated once.
  */
private[day21] def evaluateAll(
    monkeys: Map[MonkeyName, Job]
): Either[AocError, Map[MonkeyName, BigInt]] =
  val initial = monkeys.collect { case (name, Job.Yell(value)) => name -> value }
  layer(monkeys, initial)

private def missingValue(dependent: MonkeyName, dependency: MonkeyName): AocError = AocError
  .ValidationError(s"monkey ${nameValue(dependent)} has no value for ${nameValue(dependency)}")

@tailrec
private def layer(
    monkeys: Map[MonkeyName, Job],
    values: Map[MonkeyName, BigInt],
): Either[AocError, Map[MonkeyName, BigInt]] =
  if values.size == monkeys.size then Right(values)
  else
    val ready = monkeys.toSeq.collect {
      case (name, Job.Wait(operation, left, right))
        if !values.contains(name) && values.contains(left) && values.contains(right) =>
        (name, operation, left, right)
    }
    val progress = ready.foldLeft[Progress](Progress.Continue(values)) {
      case (Progress.Failed(error), _)                                  => Progress.Failed(error)
      case (Progress.Continue(updated), (name, operation, left, right)) =>
        val next =
          for
            leftValue <- updated.get(left).toRight(missingValue(name, left))
            rightValue <- updated.get(right).toRight(missingValue(name, right))
            result <- applyOperation(operation, leftValue, rightValue)
          yield updated.updated(name, result)
        next.fold(Progress.Failed.apply, Progress.Continue.apply)
    }
    progress match
      case Progress.Failed(error)     => Left(error)
      case Progress.Continue(updated) =>
        if updated.size == values.size then
          Left(AocError.ValidationError("monkey jobs contain a cycle"))
        else layer(monkeys, updated)
end layer

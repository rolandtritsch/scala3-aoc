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
): Either[AocError, Map[MonkeyName, BigInt]] = resolveValues(monkeys, yelledValues(monkeys))
  .flatMap { values =>
    Either.cond(
      values.size == monkeys.size,
      values,
      AocError.ValidationError("monkey jobs contain a cycle"),
    )
  }
end evaluateAll

/** The numbers yelled immediately by every monkey whose job is a lone number. */
private[day21] def yelledValues(monkeys: Map[MonkeyName, Job]): Map[MonkeyName, BigInt] = monkeys
  .collect { case (name, Job.Yell(value)) => name -> value }

/** Resolve every waiting monkey whose dependencies are already known, until no progress remains.
  *
  * Monkeys left unresolved are the ones the caller kept unknown — `humn` while solving part 2 —
  * rather than an error, so both parts share one resolution rule.
  */
private[day21] def resolveValues(
    monkeys: Map[MonkeyName, Job],
    values: Map[MonkeyName, BigInt],
): Either[AocError, Map[MonkeyName, BigInt]] = layer(monkeys, values)

private def missingValue(dependent: MonkeyName, dependency: MonkeyName): AocError = AocError
  .ValidationError(s"monkey ${nameValue(dependent)} has no value for ${nameValue(dependency)}")

@tailrec
private def layer(
    monkeys: Map[MonkeyName, Job],
    values: Map[MonkeyName, BigInt],
): Either[AocError, Map[MonkeyName, BigInt]] =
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
      if updated.size == values.size then Right(updated) else layer(monkeys, updated)
end layer

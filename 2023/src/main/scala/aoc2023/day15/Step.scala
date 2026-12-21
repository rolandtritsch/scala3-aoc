package aoc2023.day15

/** One initialization step: a lens label followed by its operation. */
final case class Step(label: Label, operation: Operation)

/** The step's canonical text, which is what the HASH algorithm consumes. */
private[day15] def stepText(step: Step): String = labelText(step.label) +
  operationText(step.operation)

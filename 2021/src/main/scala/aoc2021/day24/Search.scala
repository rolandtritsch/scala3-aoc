package aoc2021.day24

import aoc2021.util.AocError

/** The digits a model number may use. */
private val modelDigits: Seq[Long] = 1L to 9L

/** The extremal valid model number, or None when the program accepts no model number.
  *
  * `descending` picks the largest model number when true and the smallest when false.
  */
def findModelNumber(program: Program, descending: Boolean): Either[AocError, Option[Long]] =
  for
    transitions <- buildTransitions(program)
    acceptable <- acceptableZ(transitions)
    digits <- greedyDigits(program, acceptable, descending)
  yield digits.map(numberOf)
end findModelNumber

/** Every model number the ALU accepts ends with `z = 0`; a sequence of blocks is therefore a walk
  * through the values of `z`, and the walk can be run backwards from the accepted end state.
  */
private def buildTransitions(program: Program): Either[AocError, Seq[BlockTransitions]] = program
  .blocks.foldLeft[Either[AocError, Seq[BlockTransitions]]](Right(Vector.empty)) { (result, block) =>
    for
      built <- result
      modulus <- blockModulus(block)
      transitions <- transitionsFor(block, modulus)
    yield built :+ BlockTransitions(modulus, transitions)
  }
end buildTransitions

private def transitionsFor(
    block: Block,
    modulus: Long,
): Either[AocError, Map[(Long, Long), Transition]] = (0L until modulus)
  .foldLeft[Either[AocError, Map[(Long, Long), Transition]]](Right(Map.empty)) { (result, residue) =>
    result.flatMap { partial =>
      modelDigits.foldLeft[Either[AocError, Map[(Long, Long), Transition]]](Right(partial)) {
        (inner, digit) =>
          inner.flatMap { current =>
            validatedTransition(block, digit, residue, modulus)
              .map(transition => current.updated((residue, digit), transition))
          }
      }
    }
  }
end transitionsFor

private def validatedTransition(
    block: Block,
    digit: Long,
    residue: Long,
    modulus: Long,
): Either[AocError, Transition] = blockTransition(block, digit, residue, modulus)
  .flatMap { transition =>
    if transition.alpha <= 0 then
      Left(AocError.ValidationError(s"block transition ${transition.alpha}*q + ${transition
          .beta} is not invertible"))
    else Right(transition)
  }
end validatedTransition

/** The sets of acceptable `z` values at every block boundary, including before the first block and
  * after the last. Index `i` holds the `z` values from which blocks `i` onwards can still finish
  * with `z = 0`.
  */
private def acceptableZ(
    transitions: Seq[BlockTransitions]
): Either[AocError, IndexedSeq[Set[Long]]] = transitions.reverse
  .foldLeft[Either[AocError, IndexedSeq[Set[Long]]]](Right(Vector(Set(0L)))) {
    (result, blockTransitions) => result.map(sets => preimage(blockTransitions, sets.head) +: sets)
  }
end acceptableZ

/** Every `z` that this block maps into `targets` for some model digit.
  *
  * For a fixed residue and digit the block is `z = modulus * q + residue` mapped to
  * `alpha * q + beta`, so inverting it is solving that linear equation for the non-negative
  * quotient `q`.
  */
private def preimage(block: BlockTransitions, targets: Set[Long]): Set[Long] =
  val matches =
    for
      residue <- 0L until block.modulus
      digit <- modelDigits
      transition <- block.transitions.get((residue, digit)).toSeq
      target <- targets.toSeq
      quotient <- quotientFor(transition, target).toSeq
    yield block.modulus * quotient + residue
  matches.toSet
end preimage

/** The non-negative `q` whose transition value is `target`, when there is one. */
private def quotientFor(transition: Transition, target: Long): Option[Long] =
  val numerator = target - transition.beta
  Option.when(numerator >= 0 && numerator % transition.alpha == 0)(numerator / transition.alpha)

/** Build the model number greedily: the acceptable sets say exactly which `z` values can still be
  * completed, so taking the most preferred digit that keeps `z` inside the next set is optimal.
  */
private def greedyDigits(
    program: Program,
    acceptable: IndexedSeq[Set[Long]],
    descending: Boolean,
): Either[AocError, Option[Seq[Long]]] =
  val digitChoices = if descending then modelDigits.reverse else modelDigits
  val initial: Option[(State[Long], Seq[Long])] = acceptable.headOption.withFilter(_.contains(0L))
    .map(_ => (State(0L, 0L, 0L, 0L), Vector.empty[Long]))
  program.blocks.zip(acceptable.drop(1))
    .foldLeft[Either[AocError, Option[(State[Long], Seq[Long])]]](Right(initial)) {
      case (result, (block, nextAcceptable)) => result.flatMap {
          case None                  => Right(None)
          case Some((state, digits)) => chooseDigit(block, state, digitChoices, nextAcceptable)
              .map {
                case None                => None
                case Some((next, digit)) => Some((next, digits :+ digit))
              }
        }
    }.map(_.map { case (_, digits) => digits })
end greedyDigits

/** The first digit in `choices` whose block output is acceptable, with the state it produces. */
private def chooseDigit(
    block: Block,
    state: State[Long],
    choices: Seq[Long],
    nextAcceptable: Set[Long],
): Either[AocError, Option[(State[Long], Long)]] = choices match
  case Seq()         => Right(None)
  case digit +: rest =>
    for
      next <- runBlock(block, state, digit)
      chosen <-
        if nextAcceptable.contains(next.z) then Right(Some((next, digit)))
        else chooseDigit(block, state, rest, nextAcceptable)
    yield chosen
end chooseDigit

private def numberOf(digits: Seq[Long]): Long = digits
  .foldLeft(0L)((number, digit) => number * 10L + digit)

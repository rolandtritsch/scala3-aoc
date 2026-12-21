package aoc2022.day11

/** Simulation state: each monkey's item queue and inspection count. */
final case class State(items: Map[MonkeyId, Seq[BigInt]], inspections: Map[MonkeyId, BigInt])
end State

/** Multiply the inspection counts of the two most active monkeys after 20 rounds. */
def part1(input: Input): BigInt =
  val initial = State(
    items = input.monkeys.map(monkey => monkey.id -> monkey.items).toMap,
    inspections = input.monkeys.map(_.id -> BigInt(0)).toMap,
  )
  val after = (1 to 20).foldLeft(initial)((state, _) => runRound(input.monkeys, state))
  after.inspections.values.toSeq.sorted.reverse.take(2).product
end part1

private def runRound(monkeys: Seq[Monkey], state: State): State = monkeys.foldLeft(state)(runTurn)

private def runTurn(state: State, monkey: Monkey): State =
  val queue = state.items.getOrElse(monkey.id, Seq.empty)
  val cleared = state.copy(items = state.items.updated(monkey.id, Seq.empty))
  queue.foldLeft(cleared)((current, item) => throwItem(current, monkey, item))

private def throwItem(state: State, monkey: Monkey, item: BigInt): State =
  val worry = operate(monkey.operation, item) / 3
  val target = if worry % monkey.divisor == 0 then monkey.ifTrue else monkey.ifFalse
  val targetItems = state.items.getOrElse(target, Seq.empty) :+ worry
  val inspected = state.inspections.getOrElse(monkey.id, BigInt(0)) + 1
  State(state.items.updated(target, targetItems), state.inspections.updated(monkey.id, inspected))
end throwItem

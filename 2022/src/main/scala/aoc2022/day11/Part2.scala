package aoc2022.day11

/** Multiply the inspection counts of the two most active monkeys after 10,000 rounds. */
def part2(input: Input): BigInt =
  // Reducing every worry level modulo the product of all test divisors preserves
  // whether each monkey's test divides it, while keeping levels small.
  val modulus = input.monkeys.map(_.divisor).product
  val initial = State2(
    items = input.monkeys.map(monkey => monkey.id -> monkey.items).toMap,
    inspections = input.monkeys.map(_.id -> BigInt(0)).toMap,
  )
  val after = (1 to 10000).foldLeft(initial)((state, _) => runRound2(input.monkeys, modulus, state))
  after.inspections.values.toSeq.sorted.reverse.take(2).product
end part2

private def runRound2(monkeys: Seq[Monkey], modulus: BigInt, state: State2): State2 = monkeys
  .foldLeft(state)((current, monkey) => runTurn2(current, monkey, modulus))

private def runTurn2(state: State2, monkey: Monkey, modulus: BigInt): State2 =
  val queue = state.items.getOrElse(monkey.id, Seq.empty)
  val cleared = state.copy(items = state.items.updated(monkey.id, Seq.empty))
  queue.foldLeft(cleared)((current, item) => throwItem2(current, monkey, item, modulus))

private def throwItem2(state: State2, monkey: Monkey, item: BigInt, modulus: BigInt): State2 =
  val worry = operate(monkey.operation, item) % modulus
  val target = if worry % monkey.divisor == 0 then monkey.ifTrue else monkey.ifFalse
  val targetItems = state.items.getOrElse(target, Seq.empty) :+ worry
  val inspected = state.inspections.getOrElse(monkey.id, BigInt(0)) + 1
  State2(state.items.updated(target, targetItems), state.inspections.updated(monkey.id, inspected))
end throwItem2

package aoc2024.day13

/** Part 2's unit-conversion offset applied to both prize coordinates. */
val PrizeOffset: Long = 10000000000000L

/** Sum the fewest tokens that win every prize at the corrected prize coordinates. */
def part2(machines: Machines): Long = machines.values.map(shifted)
  .flatMap(machine => winningPresses(machine, machine.prize, None)).map(tokenCost).sum

/** The machine with `PrizeOffset` added to both of its prize coordinates. */
private def shifted(machine: ClawMachine): ClawMachine = machine
  .copy(prize = Position(machine.prize.x + PrizeOffset, machine.prize.y + PrizeOffset))

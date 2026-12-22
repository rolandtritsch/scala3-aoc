package aoc2024.day13

/** The puzzle's estimate of the most presses either button needs on a part 1 machine. */
val MaxPressesPerButton: Long = 100

/** Sum the fewest tokens that win every prize reachable within the press estimate. */
def part1(machines: Machines): Long = machines.values
  .flatMap(machine => winningPresses(machine, machine.prize, Some(MaxPressesPerButton)))
  .map(tokenCost).sum

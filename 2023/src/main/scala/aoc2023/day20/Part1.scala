package aoc2023.day20

/** Multiply total low and high pulses after pushing the button 1000 times. */
def part1(network: Network): Long =
  val finalState = (1 to 1000)
    .foldLeft(initialState(network))((state, _) => pressButton(network, state))
  finalState.lowCount * finalState.highCount

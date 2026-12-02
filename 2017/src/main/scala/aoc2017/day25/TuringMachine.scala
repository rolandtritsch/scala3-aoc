package aoc2017.day25

/** A Turing machine blueprint: its starting state, step budget, and per-state rules. */
final case class TuringMachine(initialState: Char, steps: Int, states: Map[Char, StateRules])

package aoc2022.day05

/** One crane instruction: move `count` crates from stack `from` to stack `to`. */
final case class Move(count: Int, from: Int, to: Int)
end Move

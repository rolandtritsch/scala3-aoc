package aoc2026.day05

/** Number of button presses the Elves may use. */
private val maxPresses: Int = 3

/** Sum every distinct value reachable from 0 with at most three button presses. */
def part1(buttons: Seq[Button]): Long =
  val (seen, _) = (0 until maxPresses).foldLeft((Set(0L), Set(0L))) { case ((seen, frontier), _) =>
    val next = frontier.flatMap(value => buttons.map(button => press(button, value)))
    (seen ++ next, next)
  }
  seen.sum
end part1

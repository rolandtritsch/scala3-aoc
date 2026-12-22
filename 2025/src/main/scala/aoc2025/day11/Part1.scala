package aoc2025.day11

/** Count every path from `you` to `out` through the device outputs. */
def part1(wiring: Wiring): Long =
  val (count, _) = pathsFrom(wiring, Device("you"), Device("out"), Map.empty)
  count

/** Memoized count of paths from `device` to `target`.
  *
  * The wiring is validated acyclic during parsing, so each device's count is final once computed.
  */
private def pathsFrom(
    wiring: Wiring,
    device: Device,
    target: Device,
    memo: Map[Device, Long],
): (Long, Map[Device, Long]) = memo.get(device) match
  case Some(count) => (count, memo)
  case None        =>
    if device == target then (1L, memo + (device -> 1L))
    else
      val outputs = wiring.links.getOrElse(device, Seq.empty)
      val (count, updated) = outputs.foldLeft((0L, memo)) { case ((total, known), output) =>
        val (childCount, nextKnown) = pathsFrom(wiring, output, target, known)
        (total + childCount, nextKnown)
      }
      (count, updated + (device -> count))
end pathsFrom

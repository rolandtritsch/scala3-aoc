package aoc2025.day11

/** Count every path from `svr` to `out` that visits both `dac` and `fft` (in either order). */
def part2(wiring: Wiring): Long =
  val required = Set(Device("dac"), Device("fft"))
  val (count, _) =
    pathsThrough(wiring, Device("svr"), Device("out"), required, Set.empty, Map.empty)
  count

/** Memoized count of paths from `device` to `target` that visit every `required` device.
  *
  * State is the current device plus the subset of `required` devices already on the path. The
  * wiring is validated acyclic during parsing, so a state's count is final once computed.
  */
private def pathsThrough(
    wiring: Wiring,
    device: Device,
    target: Device,
    required: Set[Device],
    visited: Set[Device],
    memo: Map[(Device, Set[Device]), Long],
): (Long, Map[(Device, Set[Device]), Long]) =
  val seen = if required.contains(device) then visited + device else visited
  val key = (device, seen)
  memo.get(key) match
    case Some(count) => (count, memo)
    case None        =>
      val (count, updated) =
        if device == target then (if required.subsetOf(seen) then 1L else 0L, memo)
        else
          val outputs = wiring.links.getOrElse(device, Seq.empty)
          outputs.foldLeft((0L, memo)) { case ((total, known), output) =>
            val (childCount, nextKnown) =
              pathsThrough(wiring, output, target, required, seen, known)
            (total + childCount, nextKnown)
          }
      (count, updated + (key -> count))
end pathsThrough

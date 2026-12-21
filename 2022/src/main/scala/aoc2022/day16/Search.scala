package aoc2022.day16

/** Most pressure released by one agent opening valves within `minutes` minutes. */
private[day16] def maxPressure(input: Input, minutes: Int): Int =
  val net = networkOf(input)
  val targetCount = net.flows.size
  def search(
      position: Int,
      time: Int,
      opened: Int,
      memo: Map[(Int, Int, Int), Int],
  ): (Int, Map[(Int, Int, Int), Int]) = memo.get((position, time, opened)) match
    case Some(value) => (value, memo)
    case None        =>
      val (best, updated) = (0 until targetCount)
        .foldLeft((0, memo)) { case ((bestSoFar, cache), next) =>
          if (opened & (1 << next)) != 0 then (bestSoFar, cache)
          else
            distanceTo(net, position, next) match
              case None           => (bestSoFar, cache)
              case Some(distance) =>
                val remaining = time - distance - 1
                if remaining <= 0 then (bestSoFar, cache)
                else
                  val (tail, nextCache) = search(next, remaining, opened | (1 << next), cache)
                  val candidate = remaining * net.flows(next) + tail
                  if candidate > bestSoFar then (candidate, nextCache) else (bestSoFar, nextCache)
        }
      (best, updated.updated((position, time, opened), best))
  end search
  search(startPosition(net), minutes, 0, Map.empty)._1
end maxPressure

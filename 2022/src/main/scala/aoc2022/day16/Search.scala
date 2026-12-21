package aoc2022.day16

/** Most pressure released by opening valves within `minutes` minutes. */
private[day16] def maxPressure(input: Input, minutes: Int): Int =
  val targets = input.valves.values.filter(_.flowRate > 0).toVector
    .sortBy(valve => valveNameValue(valve.name))
  val targetCount = targets.size
  val flows = targets.map(_.flowRate)
  val fromStart = shortestDistances(input, startValve)
  val fromTarget = targets.map(target => shortestDistances(input, target.name))
  val startDistances = targets.map(target => fromStart.get(target.name))
  val distances = fromTarget.map(distanceMap => targets.map(target => distanceMap.get(target.name)))
  val memoKey = (position: Int, time: Int, opened: Int) => (position, time, opened)
  def search(
      position: Int,
      time: Int,
      opened: Int,
      memo: Map[(Int, Int, Int), Int],
  ): (Int, Map[(Int, Int, Int), Int]) = memo.get(memoKey(position, time, opened)) match
    case Some(value) => (value, memo)
    case None        =>
      val (best, updated) = (0 until targetCount)
        .foldLeft((0, memo)) { case ((bestSoFar, cache), next) =>
          if (opened & (1 << next)) != 0 then (bestSoFar, cache)
          else
            val distance =
              if position == targetCount then startDistances(next) else distances(position)(next)
            distance match
              case Some(value) =>
                val remaining = time - value - 1
                if remaining <= 0 then (bestSoFar, cache)
                else
                  val (tail, nextCache) = search(next, remaining, opened | (1 << next), cache)
                  val candidate = remaining * flows(next) + tail
                  if candidate > bestSoFar then (candidate, nextCache) else (bestSoFar, nextCache)
              case None => (bestSoFar, cache)
        }
      (best, updated.updated(memoKey(position, time, opened), best))
  end search
  search(targetCount, minutes, 0, Map.empty)._1
end maxPressure

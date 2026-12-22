package aoc2024.day19

/** Count designs that can be assembled from the available towel patterns. */
def part1(onsen: Onsen): Int = onsen.designs.count(design => canMake(onsen.towels, design.stripes))

/** Whether `stripes` can be segmented into available towel patterns at any suffix. */
private def canMake(towels: Seq[Towel], stripes: Seq[Stripe]): Boolean =
  val length = stripes.length
  // reachable(i) means the suffix starting at i can be covered by towels;
  // computed from the end so each index only uses already-known later indices.
  val reachable = Array.fill(length + 1)(false)
  reachable(length) = true
  for index <- (length - 1) to 0 by -1 do
    reachable(index) = towels.exists { towel =>
      matchesAt(stripes, index, towel.pattern) && reachable(index + towel.pattern.length)
    }
  reachable(0)
end canMake

/** Whether `pattern` occurs in `stripes` starting at `start`. */
private def matchesAt(stripes: Seq[Stripe], start: Int, pattern: Seq[Stripe]): Boolean =
  start + pattern.length <= stripes.length &&
    pattern.indices.forall(offset => stripes(start + offset) == pattern(offset))

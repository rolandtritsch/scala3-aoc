package aoc2024.day19

/** Whether `pattern` occurs in `stripes` starting at `start`. */
def matchesAt(stripes: Seq[Stripe], start: Int, pattern: Seq[Stripe]): Boolean =
  start + pattern.length <= stripes.length &&
    pattern.indices.forall(offset => stripes(start + offset) == pattern(offset))

package aoc2024.day05

/** Sum the middle page numbers of the updates that are already correctly ordered. */
def part1(queue: PrintQueue): Int = queue.updates
  .withFilter(update => isCorrectlyOrdered(queue.rules, update))
  .map(update => pageValue(middlePage(update))).sum

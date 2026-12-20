package aoc2020.day07

private val shinyGold: BagColor = bagColor("shiny gold")

/** Count bag colors that can eventually contain at least one shiny gold bag. */
def part1(input: Input): Int =
  val parentsByChild = rulesByColor(input)
    .foldLeft(Map.empty[BagColor, Set[BagColor]]) { case (index, (parent, contents)) =>
      contents.foldLeft(index) { (current, item) =>
        current.updated(item.bag, current.getOrElse(item.bag, Set.empty) + parent)
      }
    }
  ancestorColors(shinyGold, parentsByChild).size
end part1

private def ancestorColors(
    target: BagColor,
    parentsByChild: Map[BagColor, Set[BagColor]],
): Set[BagColor] =
  @scala.annotation.tailrec
  def loop(frontier: Set[BagColor], visited: Set[BagColor]): Set[BagColor] =
    if frontier.isEmpty then visited
    else
      val next = frontier.flatMap(color => parentsByChild.getOrElse(color, Set.empty)) -- visited
      loop(next, visited ++ next)
  loop(Set(target), Set(target)) - target
end ancestorColors

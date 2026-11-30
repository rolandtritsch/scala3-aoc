package aoc2017.day12

def part2(input: Input): Int =
  @scala.annotation.tailrec
  def bfs(visited: Set[Int], queue: List[Int]): Set[Int] = queue match
    case Nil             => visited
    case current :: rest =>
      if visited.contains(current) then bfs(visited, rest)
      else
        val newVisited = visited + current
        val neighbors = input.programs.get(current).map(_.connections).getOrElse(Set.empty)
        val newQueue = rest ++ neighbors.filterNot(newVisited.contains)
        bfs(newVisited, newQueue)
  end bfs

  @scala.annotation.tailrec
  def countGroups(remaining: Set[Int], groups: Int): Int = remaining match
    case s if s.isEmpty => groups
    case _              =>
      val start = remaining.head
      val group = bfs(Set.empty, List(start))
      countGroups(remaining -- group, groups + 1)
  end countGroups

  countGroups(input.programs.keySet, 0)

end part2

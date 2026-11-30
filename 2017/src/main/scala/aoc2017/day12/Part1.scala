package aoc2017.day12

def part1(input: Input): Int =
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

  bfs(Set.empty, List(0)).size

end part1

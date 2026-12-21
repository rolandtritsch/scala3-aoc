package aoc2022.day07

/** One command from the terminal session, with its `ls` output kept as one listing. */
enum Record:
  case Navigate(target: Target)
  case List(entries: Seq[Entry])

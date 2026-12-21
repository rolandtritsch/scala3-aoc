package aoc2022.day07

/** Total size of every directory: its own files plus everything nested beneath it.
  *
  * A directory's total is the sum of the sizes of the files it holds and the totals of its
  * subdirectories. A subdirectory's path is one segment longer than its parent's, so summing
  * directories from deepest to shallowest guarantees every subdirectory total is known before its
  * parent needs it.
  */
def directorySizes(input: Input): Map[Path, Long] = input.directories.toSeq
  .sortBy { case (path, _) => -path.segments.size }
  .foldLeft(Map.empty[Path, Long]) { case (sizes, (path, entries)) =>
    val total = entries.foldLeft(0L) {
      case (sum, Entry.File(_, size))   => sum + size
      case (sum, Entry.Directory(name)) => sum + sizes.getOrElse(childPath(path, name), 0L)
    }
    sizes.updated(path, total)
  }
end directorySizes

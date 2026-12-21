package aoc2022.day07

/** Total disk space available on the device. */
private val totalDiskSpace: Long = 70000000L

/** Unused space the system update requires. */
private val requiredUnusedSpace: Long = 30000000L

/** Total size of the smallest directory whose deletion frees enough space for the update.
  *
  * Deleting a directory frees its total size, so the directory must be at least the shortfall
  * between the required and the currently unused space. `None` when no directory is large enough,
  * e.g. when even deleting the outermost directory leaves too little free space.
  */
def part2(input: Input): Option[Long] =
  val sizes = directorySizes(input)
  val usedSpace = sizes.getOrElse(rootPath, 0L)
  val shortfall = requiredUnusedSpace - (totalDiskSpace - usedSpace)
  sizes.values.filter(_ >= shortfall).minOption

package aoc2022.day07

/** One line of `ls` output inside a directory: a file with its size or a subdirectory. */
enum Entry:
  case File(name: String, size: Long)
  case Directory(name: DirName)
end Entry

/** The name an entry is listed under; files and directories share one namespace. */
private[day07] def entryName(entry: Entry): String = entry match
  case Entry.File(name, _)   => name
  case Entry.Directory(name) => dirNameValue(name)

/** Whether a listing contains a directory entry with the given name. */
private[day07] def listsDirectory(entries: Seq[Entry], name: DirName): Boolean = entries.exists {
  case Entry.Directory(listed) => dirNameValue(listed) == dirNameValue(name)
  case Entry.File(_, _)        => false
}

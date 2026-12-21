package aoc2022.day07

/** The validated filesystem: every directory's entries, keyed by its absolute path.
  *
  * A map is used instead of a sequence because the session navigates by path and revisits
  * directories, so a directory's contents are looked up by where it lives, not by when it was
  * listed. A directory that was never listed has no entries.
  */
final case class Input(directories: Map[Path, Seq[Entry]])
end Input

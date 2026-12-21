package aoc2022.day07

/** The absolute location of a directory in the filesystem tree; `/` is the empty path. */
final case class Path(segments: Seq[DirName])
end Path

/** The outermost directory `/`. */
private[day07] val rootPath: Path = Path(Seq.empty)

/** The directory named `name` directly inside `path`. */
private[day07] def childPath(path: Path, name: DirName): Path = Path(path.segments :+ name)

/** The directory containing `path`, or `None` for the root. */
private[day07] def parentPath(path: Path): Option[Path] = Option
  .when(path.segments.nonEmpty)(Path(path.segments.init))

/** Render a path as the puzzle's slash-separated text, e.g. `/a/e`. */
private[day07] def pathText(path: Path): String =
  if path.segments.isEmpty then "/" else path.segments.map(dirNameValue).mkString("/", "/", "")

package aoc2023.day25

/** Accumulated diagram state while parsing the component lines. */
private final case class ParseState(
    components: Vector[String],
    known: Set[String],
    connections: Vector[Connection],
    connectionKeys: Set[(String, String)],
)

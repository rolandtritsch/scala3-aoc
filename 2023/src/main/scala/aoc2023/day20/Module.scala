package aoc2023.day20

/** A module with its name, kind, and ordered destination modules. */
final case class Module(name: String, kind: ModuleKind, destinations: Seq[String])

package aoc2023.day20

/** A validated module network with the typed modules by name and each module's input sources. */
final case class Network(modules: Map[String, Module], inputs: Map[String, Set[String]])

package aoc2017.day24

/** One magnetic component with two ports, each identified by its pin count. */
final case class Component(first: Int, second: Int):

  /** The component's strength: the sum of its two port pin counts. */
  def strength: Int = first + second

  /** The other port's pin count when this component is connected on `port`. */
  def otherEnd(port: Int): Option[Int] =
    if first == port then Some(second) else Option.when(second == port)(first)

end Component

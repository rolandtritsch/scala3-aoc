package aoc2021.day23

/** The four amphipod species, with their one-step energy cost. */
enum Species(val moveCost: Int):
  case Amber extends Species(1)
  case Bronze extends Species(10)
  case Copper extends Species(100)
  case Desert extends Species(1000)

  /** The home room index, matching the left-to-right order A-D. */
  def room: Int = ordinal

  /** The hallway column directly outside this species' home room. */
  def roomColumn: Int = 2 + 2 * ordinal

  /** The packed cell value distinguishing a species from an empty cell. */
  def code: Int = ordinal + 1
end Species

private val speciesValues: IndexedSeq[Species] = Species.values.toIndexedSeq

private[day23] def speciesFromCode(code: Int): Option[Species] = Option
  .when(code >= 1 && code <= speciesValues.length)(speciesValues(code - 1))

package aoc2018.day22

/** A region's type, derived from its erosion level modulo 3, with that type's risk level. */
enum Region:
  case Rocky, Wet, Narrow

  def risk: Int = this match
    case Rocky  => 0
    case Wet    => 1
    case Narrow => 2

end Region

/** The region type whose erosion level reduces, modulo 3, to the matched value; `2` is the only
  * remaining value, so the fallback is narrow.
  */
def regionFrom(erosionLevel: Int): Region = (erosionLevel % 3) match
  case 0 => Region.Rocky
  case 1 => Region.Wet
  case _ => Region.Narrow

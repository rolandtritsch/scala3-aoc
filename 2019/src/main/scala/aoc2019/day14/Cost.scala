package aoc2019.day14

import scala.annotation.tailrec

/** Minimum ORE required to produce `fuelAmount` units of FUEL.
  *
  * Works backwards from FUEL: for each needed chemical, runs its reaction as many times as needed
  * (accounting for surplus from previous reactions), then schedules the input chemicals. Repeats
  * until only ORE remains.
  */
def oreRequired(reactions: Reactions, fuelAmount: Long): Long =

  /** One step: consume as much of `chem` from surplus as possible. */
  def useSurplus(
      chem: Chemical,
      need: Long,
      surplus: Map[Chemical, Long],
  ): (Long, Map[Chemical, Long]) = surplus.get(chem) match
    case None       => (need, surplus)
    case Some(have) =>
      val used = need.min(have)
      val remaining = have - used
      val newSurplus = if remaining > 0 then surplus.updated(chem, remaining) else surplus - chem
      (need - used, newSurplus)
  end useSurplus

  @tailrec
  def loop(needed: Seq[(Chemical, Long)], surplus: Map[Chemical, Long], oreUsed: Long): Long =
    needed match
      case Seq()                => oreUsed
      case (chem, need) +: rest =>
        if chem == Chemical.Ore then loop(rest, surplus, oreUsed + need)
        else
          val (remainingNeed, updatedSurplus) = useSurplus(chem, need, surplus)
          if remainingNeed <= 0 then loop(rest, updatedSurplus, oreUsed)
          else
            val reaction = reactions.byOutput(chem)
            val batchSize = reaction.output.amount
            val batches = (remainingNeed + batchSize - 1) / batchSize
            val produced = batches * batchSize
            val newSurplus =
              if produced > remainingNeed then
                updatedSurplus
                  .updated(chem, updatedSurplus.getOrElse(chem, 0L) + (produced - remainingNeed))
              else updatedSurplus
            val newNeeded = reaction.inputs.map(q => (q.chemical, q.amount * batches))
            loop(newNeeded ++ rest, newSurplus, oreUsed)
  end loop

  loop(Seq((Chemical.Fuel, fuelAmount)), Map.empty, 0L)
end oreRequired

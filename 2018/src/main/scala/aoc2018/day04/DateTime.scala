package aoc2018.day04

/** A calendar timestamp for a guard observation, precise to the minute. */
final case class DateTime(year: Int, month: Int, day: Int, hour: Int, minute: Int)

object DateTime:

  given Ordering[DateTime] = (left, right) =>
    val byYear = left.year.compare(right.year)
    if byYear != 0 then byYear
    else
      val byMonth = left.month.compare(right.month)
      if byMonth != 0 then byMonth
      else
        val byDay = left.day.compare(right.day)
        if byDay != 0 then byDay
        else
          val byHour = left.hour.compare(right.hour)
          if byHour != 0 then byHour else left.minute.compare(right.minute)
  end given

end DateTime

package services.cinemas.uk

import java.time.{DayOfWeek, LocalDate}
import java.util.Locale

import services.cinemas.common.ScrapeDates

/**
 * A UK venue's printed day, "Sat 5th December", "Friday 11 December" or "Fri 15 January 2027", placed in a year. A day with no
 * year goes through [[ScrapeDates.upcomingDate]]; the printed weekday must then fall on the date, so a day the page still prints
 * from months ago is dropped rather than read as the same date of next year.
 */
private[uk] object UkPrintedDay {

  /** weekday, day (ordinal suffix allowed), month name, optional year. */
  val Pattern = """(?i)\b(Mon|Tue|Wed|Thu|Fri|Sat|Sun)[a-z]*\.?,?\s+(\d{1,2})(?:st|nd|rd|th)?\s+([A-Za-z]{3,9})(?:\s+(20\d\d))?""".r

  private val Weekdays: Map[String, DayOfWeek] = DayOfWeek.values.map(day => day.name.take(3).toLowerCase(Locale.ROOT) -> day).toMap

  /** The date of a [[Pattern]] match, or none when its month is no month, the day does not exist, or its weekday does not fall on it. */
  def date(printed: scala.util.matching.Regex.Match, today: LocalDate): Option[LocalDate] = {
    val weekday = Weekdays(printed.group(1).toLowerCase(Locale.ROOT))
    for {
      month    <- ScrapeDates.englishMonth(printed.group(3))
      dayMonth <- ScrapeDates.monthDay(printed.group(2).toInt, month)
      day      <- Option(printed.group(4)).map(year => dayMonth.atYear(year.toInt)).orElse(ScrapeDates.upcomingDate(dayMonth, today))
      if day.getDayOfWeek == weekday
    } yield day
  }
}

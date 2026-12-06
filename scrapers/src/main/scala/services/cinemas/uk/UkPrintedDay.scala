package services.cinemas.uk

import java.time.{DayOfWeek, LocalDate}
import java.util.Locale

import services.cinemas.common.ScrapeDates

/**
 * A UK venue's printed day, "Sat 5th December", "Friday 11 December" or "Fri 15 January 2027", placed in a year. A day with no
 * year goes through [[ScrapeDates.upcomingDate]]; the printed weekday must then fall on the date, so a day the page still prints
 * from months ago is dropped rather than read as the same date of next year. [[MonthFirstPattern]] reads the same day with its month
 * first ("Wednesday December 9th").
 */
private[uk] object UkPrintedDay {

  /** weekday, day (ordinal suffix allowed), month name, optional year. */
  val Pattern = """(?i)\b(Mon|Tue|Wed|Thu|Fri|Sat|Sun)[a-z]*\.?,?\s+(\d{1,2})(?:st|nd|rd|th)?\s+([A-Za-z]{3,9})(?:\s+(20\d\d))?""".r

  /** weekday, month name, day (ordinal suffix allowed), optional year. */
  val MonthFirstPattern = """(?i)\b(Mon|Tue|Wed|Thu|Fri|Sat|Sun)[a-z]*\.?,?\s+([A-Za-z]{3,9})\s+(\d{1,2})(?:st|nd|rd|th)?\b(?:\s+(20\d\d))?""".r

  private val Weekdays: Map[String, DayOfWeek] = DayOfWeek.values.map(day => day.name.take(3).toLowerCase(Locale.ROOT) -> day).toMap

  /** The date of a [[Pattern]] match, or none when its month is no month, the day does not exist, or its weekday does not fall on it. */
  def date(printed: scala.util.matching.Regex.Match, today: LocalDate): Option[LocalDate] =
    dated(printed.group(1), printed.group(2), printed.group(3), Option(printed.group(4)), today)

  /** The date of a [[MonthFirstPattern]] match, on the same terms as [[date]]. */
  def monthFirstDate(printed: scala.util.matching.Regex.Match, today: LocalDate): Option[LocalDate] =
    dated(printed.group(1), printed.group(3), printed.group(2), Option(printed.group(4)), today)

  private def dated(weekdayText: String, dayText: String, monthText: String, yearText: Option[String], today: LocalDate): Option[LocalDate] = {
    val weekday = Weekdays(weekdayText.toLowerCase(Locale.ROOT))
    for {
      month    <- ScrapeDates.englishMonth(monthText)
      dayMonth <- ScrapeDates.monthDay(dayText.toInt, month)
      day      <- yearText.map(year => dayMonth.atYear(year.toInt)).orElse(ScrapeDates.upcomingDate(dayMonth, today))
      if day.getDayOfWeek == weekday
    } yield day
  }
}

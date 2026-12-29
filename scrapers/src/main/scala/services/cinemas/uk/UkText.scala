package services.cinemas.uk

import tools.Whitespace.collapsedSpaces
import models.Movie

/** Text as a UK venue's page shows it: a non-breaking space (jsoup keeps `&nbsp;` as one) is a space, a run of them one. */
private[uk] object UkText {
  extension (text: String)
    def plain: String = text.collapsedSpaces

    /** A running time written as hours and minutes ("1h 38m", "2 hours 4 minutes", "95 mins", "3h"): its minutes; none when it names no time. */
    def hoursAndMinutes: Option[Int] = {
      val hours   = Hours.findFirstMatchIn(text).map(_.group(1).nn.toInt * 60).getOrElse(0) // `.nn`: the group is mandatory
      val minutes = Minutes.findFirstMatchIn(text).map(_.group(1).nn.toInt).getOrElse(0) // `.nn`: the group is mandatory
      Some(hours + minutes).filter(_ > 0)
    }

  /** A film as a listing prints its title: one ending in a bracketed production year ("Elf (2003)") is the film's title and its year, the printed title kept as the raw one. */
  def movieTitled(printed: String): Movie = printed match {
    case BracketedYear(title, year) => Movie(title = title.nn.plain, releaseYear = Some(year.nn.toInt), rawTitle = Some(printed)) // `.nn`: the pattern's groups bound here are mandatory
    case _                          => Movie(title = printed)
  }

  private val BracketedYear = """^(.*\S)\s*\(((?:19|20)\d\d)\)$""".r
  private val Hours   = """(?i)(\d+)\s*h(?:ours?|rs?)?\b""".r
  private val Minutes = """(?i)(\d+)\s*m(?:in(?:ute)?s?)?\b""".r
}

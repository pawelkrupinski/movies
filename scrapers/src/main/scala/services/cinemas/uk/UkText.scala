package services.cinemas.uk

/** Text as a UK venue's page shows it: a non-breaking space (jsoup keeps `&nbsp;` as one) is a space, a run of them one. */
private[uk] object UkText {
  extension (text: String)
    def plain: String = text.replaceAll("""[\s ]+""", " ").trim

    /** A running time written as hours and minutes ("1h 38m", "2 hours 4 minutes", "95 mins", "3h"): its minutes; none when it names no time. */
    def hoursAndMinutes: Option[Int] = {
      val hours   = Hours.findFirstMatchIn(text).map(_.group(1).toInt * 60).getOrElse(0)
      val minutes = Minutes.findFirstMatchIn(text).map(_.group(1).toInt).getOrElse(0)
      Some(hours + minutes).filter(_ > 0)
    }

  private val Hours   = """(?i)(\d+)\s*h(?:ours?|rs?)?\b""".r
  private val Minutes = """(?i)(\d+)\s*m(?:in(?:ute)?s?)?\b""".r
}

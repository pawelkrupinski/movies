package services.cinemas.uk

import java.time.LocalTime

import scala.util.matching.Regex

/** A time of day as a UK venue prints it in words: "7pm", "10.30am", "7:30 pm" (the minutes optional, the dot or colon either). */
private[uk] object UkPrintedTime {

  private val Clock = """(?i)\b(\d{1,2})(?:[.:](\d{2}))?\s*([ap])m\b""".r

  /** The first time in `text`, `None` when it prints none or an hour no 12-hour clock has. */
  def first(text: String): Option[LocalTime] = Clock.findFirstMatchIn(text).flatMap(at)

  /** The first time in `text` that `pattern` finds, whose first three groups are the hour, the minutes and the "a" or "p". */
  def matching(pattern: Regex, text: String): Option[LocalTime] = pattern.findFirstMatchIn(text).flatMap(at)

  private def at(printed: Regex.Match): Option[LocalTime] = {
    val hour = printed.group(1).nn.toInt // `.nn`: the group is mandatory
    if hour < 1 || hour > 12 then None
    else Some(LocalTime.of(hour % 12 + (if printed.group(3).nn.equalsIgnoreCase("p") then 12 else 0), Option(printed.group(2)).fold(0)(_.toInt))) // `.nn`: the group is mandatory
  }
}

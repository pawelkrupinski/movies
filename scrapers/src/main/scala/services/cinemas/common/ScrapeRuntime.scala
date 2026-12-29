package services.cinemas.common

/** Runtimes as the cinema pages spell them, in minutes. */
private[cinemas] object ScrapeRuntime {

  private val RuntimeHours   = """(?i)(\d+)\s*(?:godz|h\b)""".r
  private val RuntimeMinutes = """(?i)(\d+)\s*m(?:in|\b)""".r

  /** A runtime's minutes from the hour and minute counts a pattern captured, either group possibly unmatched (`null`):
   *  "PT1H30M"'s `1` and `30` → 90, "95min"'s `null` and `95` → 95; none past `Int`'s range. */
  def minutesOf(hours: String | Null, minutes: String | Null): Option[Int] = {
    val hourCount   = Option(hours).fold(Option(0))(_.toIntOption)
    val minuteCount = Option(minutes).fold(Option(0))(_.toIntOption)
    for h <- hourCount; m <- minuteCount; total = h.toLong * 60 + m if total <= Int.MaxValue yield total.toInt
  }

  /** [[minutesOf]] as a running time: none when both counts are absent or zero ("0h 0m", an empty match). */
  def positiveMinutesOf(hours: String | Null, minutes: String | Null): Option[Int] = minutesOf(hours, minutes).filter(_ > 0)

  /** A runtime spelled in hours and minutes — "1 godz. 53 min", "3 godz 03 min",
   *  "95 min", "ok. 85 MIN", "1h 50m" — in minutes; `None` when neither part is present. */
  def hoursMinutesRuntime(s: String): Option[Int] = {
    val hours   = RuntimeHours.findFirstMatchIn(s).flatMap(_.group(1).nn.toIntOption).getOrElse(0) // `.nn`: the group is mandatory
    val minutes = RuntimeMinutes.findFirstMatchIn(s).flatMap(_.group(1).nn.toIntOption).getOrElse(0) // `.nn`: the group is mandatory
    Some(hours.toLong * 60 + minutes).filter(t => t > 0 && t <= Int.MaxValue).map(_.toInt)
  }

  private val IsoDuration = """PT(?:(\d+)H)?(?:(\d+)M)?""".r

  /** An ISO-8601 time duration ("PT1H41M", "PT95M", "PT2H") in minutes, when it lies within `atLeast`..`atMost`
   *  (inclusive; by default any positive one); `None` for anything else, an empty "PT" included. The first
   *  "PT…" in `s` is read, a trailing seconds part ignored. A venue that also distrusts a particular value
   *  (a ticketing default) filters that itself. */
  def isoDurationMinutes(s: String, atLeast: Int = 1, atMost: Int = Int.MaxValue): Option[Int] =
    IsoDuration.findFirstMatchIn(s).flatMap(m => minutesOf(m.group(1), m.group(2))).filter(m => m >= atLeast && m <= atMost)

  private val MinutesCount = """(\d+)\s*min""".r

  /** The first "<n> min" in `s` — "119 min.", "45min", "Czas: 90 minut" — as its minutes; `None` when there is none.
   *  Case-sensitive, as every client reading it was: "MIN" is no match. */
  def runtimeMinutesIn(s: String): Option[Int] = MinutesCount.findFirstMatchIn(s).flatMap(_.group(1).nn.toIntOption) // `.nn`: the group is mandatory

  /** Whether `minutes` is a feature film's running time (30 to 300 minutes): a venue whose runtime field may hold a
   *  stray number (a price, an age, a short's minutes) keeps only one in this range. */
  def isFeatureLength(minutes: Int): Boolean = minutes >= 30 && minutes <= 300

  private val DigitRun = """(\d+)""".r

  /** The first run of digits in `s` as a number: a runtime field's minutes ("120 min"); none past `Int`'s range. */
  def firstNumberIn(s: String): Option[Int] = DigitRun.findFirstMatchIn(s).flatMap(_.group(1).nn.toIntOption) // `.nn`: the group is mandatory
}

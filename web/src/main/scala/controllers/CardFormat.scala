package controllers

import java.time.format.DateTimeFormatter
import java.time.{LocalDate, LocalDateTime}

/** Stateless display formatters shared by the serving-side Scala controllers
 *  and the Twirl templates (a plain Scala object is callable from both). These
 *  were duplicated across [[MovieController]], [[PlanController]], and several
 *  `_*.scala.html` partials — centralised here so the rendered strings stay in
 *  lock-step (and snapshot-stable) wherever a time / date / runtime is shown.
 */
object CardFormat {

  private val TimeFmt = DateTimeFormatter.ofPattern("HH:mm")

  /** A showtime clock as `HH:mm` (e.g. "17:30"). Used by the JSON API payloads
   *  and the OG-card showtime chips. */
  def time(dateTime: LocalDateTime): String = dateTime.format(TimeFmt)

  /** A long date label in `locale` ("Czwartek 4 czerwca" / "Thursday 4 June", year
   *  appended only when it isn't `today`'s). Shown on the listing date headers, the
   *  JSON API's day labels, and the city OG card, each passing its schedule's `asOf`
   *  and its city's language. */
  def date(d: LocalDate, today: LocalDate, locale: java.util.Locale): String = DateFormatter.format(d, today, locale)

  /** The compact runtime pill text the card / detail templates render between
   *  `<span class="pill runtime">…</span>`: "2h" on a whole hour, "55min" under an hour,
   *  otherwise "1h 50min" -- the cases of `test/resources/runtime-format.json`, which iOS and
   *  Android read too. Callers guard on `> 0`. */
  def runtimePill(mins: Int): String = {
    val (hours, minutes) = (mins / 60, mins % 60)
    if (hours == 0) s"${minutes}min" else if (minutes == 0) s"${hours}h" else s"${hours}h ${minutes}min"
  }

  /** The IMDb / Filmweb pill's score: one decimal, always, with a dot in every locale -- the cases of
   *  `test/resources/rating-score.json`, which iOS and Android read too. */
  def ratingScore(score: Double): String = "%.1f".formatLocal(java.util.Locale.ROOT, score)

  /** The spaced runtime text ("0h 55min" / "1h 42min") the OG city card draws —
   *  always shows the minutes part, distinct from [[runtimePill]] only at a whole
   *  hour, where this keeps the "2h 0min" form. */
  def runtimeText(mins: Int): String = s"${mins / 60}h ${mins % 60}min"
}

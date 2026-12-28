package services.enrichment

/** What Filmweb's `live/search` accepts as a query. */
object FilmwebSearchQuery {

  /** The longest query Filmweb answers: 120 characters answer, 121 or more answer HTTP 400 (probed 2026-12-06). An
   *  event title past it ("Female Landscape: Krwawa hrabina (po filmie spotkanie z ...)") failed every rating fetch,
   *  so its film never had a Filmweb rating run (Alert backtest #57). */
  val MaxLength = 120

  /** `query` cut to the whole words that fit in [[MaxLength]]: the film's name leads an event title, and the pick
   *  still checks title, year and director, so a cut tail costs no wrong match. */
  def withinLimit(query: String): String =
    if query.length <= MaxLength then query
    else {
      val head      = query.take(MaxLength + 1)
      val lastSpace = head.lastIndexOf(' ')
      (if lastSpace > 0 then head.take(lastSpace) else query.take(MaxLength)).trim
    }
}

package views

import controllers.{DroppedRow, FallbackRow, FlaggedRow, ServiceRow}
import models.Country
import testsupport.RootUrls.given

/** The /uptime page as rendered, every section empty but those a spec fills. */
object UptimePage {
  def html(failing: Seq[FlaggedRow] = Nil, gone: Seq[FlaggedRow] = Nil, onFallback: Seq[FallbackRow] = Nil,
           cinemasByCity: Seq[(String, Seq[ServiceRow])] = Nil, thin: Seq[FlaggedRow] = Nil, hiddenThin: Int = 0,
           dropped: Seq[DroppedRow] = Nil, current: Country = Country.Poland): String =
    views.html.uptime(failing, gone, zero = Nil, onFallback, cinemasByCity, services = Nil, other = Nil,
      thin = thin, hiddenThin = hiddenThin, dropped = dropped, current = current).body
}

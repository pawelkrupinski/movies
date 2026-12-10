package clients.tools

import models.{Cinema, WebediaTheaterId}

/** A roster's venue by its SensaCine / Filmstarts theater id, for the specs and recorders of one venue's own site. */
object WebediaVenues {
  def at(theaterIdByCinema: Map[Cinema, WebediaTheaterId], id: WebediaTheaterId): Cinema =
    theaterIdByCinema.collectFirst { case (cinema, `id`) => cinema }.getOrElse(sys.error(s"no roster venue with theater id $id"))
}

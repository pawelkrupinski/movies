package clients.tools

import _root_.tools.{HttpFetch, RealHttpFetch}
import models._
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.TicketsolveClient

import java.time.LocalDate

/** Measure every UK Ticketsolve venue live — film and showtime count and last date, the
 *  measurement the catalogue's wiring was decided on — and, with `--record`, re-record
 *  the feeds TicketsolveClientSpec replays under test/resources/fixtures/ticketsolve/.
 *  Pass client names to run only those. */
object WriteTicketsolve extends VenueMeasure.PlatformProgram[(String, Cinema)]("WriteTicketsolve", "Ticketsolve",
  recorded = Set("mwldan", "nervecentre", "pocklingtonartscentre", "watershed", "chapter", "theatrcolwyn",
    "pontardaweartscentre", "neuadddwyfor", "number8")) {
  protected val venues: Seq[(String, Cinema)] = Seq(
    "mwldan"               -> UkRoster("TheatrMwldanCardigan"),
    "nervecentre"          -> UkRoster("NerveCentreLondonderry"),
    "pocklingtonartscentre" -> UkRoster("PocklingtonArtsCentre"),
    "aberystwythartscentre" -> UkRoster("AberystwythArtsCentre"),
    "artscentre"            -> UkRoster("ArtsCentreStamford"),
    "chapter"               -> UkRoster("ChapterCardiff"),
    "gwynhall"              -> UkRoster("GwynHallNeath"),
    "neuadddwyfor"          -> UkRoster("NeuaddDwyforPwllheli"),
    "number8"               -> UkRoster("Number8Pershore"),
    "pontardaweartscentre"  -> UkRoster("PontardaweArtsCentre"),
    "theatrcolwyn"          -> UkRoster("TheatrColwyn"),
    "torchtheatre"          -> UkRoster("TorchTheatreMilfordHaven"),
    "watershed"             -> UkRoster("WatershedBristol"),
    "wyeside"               -> UkRoster("WyesideArtsCentreBuilthWells")
  )

  protected def client(venue: (String, Cinema)): String = venue._1
  protected def cinema(venue: (String, Cinema)): Cinema = venue._2
  protected def fetch(venue: (String, Cinema), http: HttpFetch, today: LocalDate): Seq[CinemaMovie] =
    new TicketsolveClient(http, client(venue), cinema(venue), today).fetch()

  def main(args: Array[String]): Unit = measure(args, new RealHttpFetch())
}

package clients.tools

import _root_.tools.{HttpFetch, RealHttpFetch}
import models._
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.SpektrixClient

import java.time.LocalDate

/** Measure every UK Spektrix venue live — its film and showtime count and last date, the
 *  measurement the catalogue's wiring was decided on — and, with `--record`, re-record
 *  the clients SpektrixClientSpec replays under test/resources/fixtures/spektrix/. Pass
 *  client names to measure only those. */
object WriteSpektrix extends VenueMeasure.PlatformProgram[(String, Cinema, Option[String])]("WriteSpektrix", "Spektrix",
  recorded = Set("ica", "galadurham", "broadwaynottingham", "theatresevern", "theploughartscentre", "dundeeca",
    "brewhousetaunton", "breweryarts", "leedsheritagetheatres", "lighthousepoole", "dukeslancaster")) {
  protected val venues: Seq[(String, Cinema, Option[String])] = Seq(
    ("ica", UkRoster("InstituteOfContemporaryArts"), None),
    ("arcstockton", UkRoster("ARCStocktonOnTees"), None),
    ("breweryarts", UkRoster("BreweryArtsCentreKendal"), None),
    ("brewhousetaunton", UkRoster("TauntonBrewhouse"), None),
    ("broadwaynottingham", UkRoster("BroadwayCinemaNottingham"), None),
    ("buxtonoperahouse", UkRoster("BuxtonCinemaPavilionArtsCentre"), Some("Pavilion Arts Centre")),
    ("cumbernauldtheatretrust", UkRoster("LanternhouseCinema"), None),
    ("dartington", UkRoster("BarnCinemaDartingtonArtCentre"), None),
    ("derbyquad", UkRoster("QuadDerby"), None),
    ("electricpalace", UkRoster("ElectricPalaceBridport"), None),
    ("falkirkcommunitytrust", UkRoster("HippodromeBoNess"), Some("Hippodrome")),
    ("galadurham", UkRoster("GalaCinemaDurham"), Some("Gala Theatre & Cinema")),
    ("galadurham", UkRoster("EmpireTheatreConsett"), Some("Consett Empire")),
    ("haverhillartscentre", UkRoster("HaverhillArtsCentre"), None),
    ("junctiongoole", UkRoster("JunctionGoole"), None),
    ("leedsheritagetheatres", UkRoster("HydeParkPictureHouse"), Some("Hyde Park Picture House")),
    ("lichfieldgarrick", UkRoster("LichfieldGarrickTheatreStudio"), Some("Studio")),
    ("lowtherpavilion", UkRoster("LowtherPavilionLytham"), None),
    ("macbirmingham", UkRoster("MidlandsArtsCentreBirmingham"), None),
    ("maltingsberwick", UkRoster("TheMaltingsBerwickUponTweed"), None),
    ("marinatheatre", UkRoster("MarinaTheatreLowestoft"), None),
    ("mowlemswanage", UkRoster("MowlemTheatre"), None),
    ("plymouthartscentre", UkRoster("PlymouthArtsCinema"), None),
    ("richmix", UkRoster("RichMixBethnalGreen"), None),
    ("rosestheatretewkesbury", UkRoster("RosesTheatreTewkesbury"), None),
    ("theatresevern", UkRoster("OldMarketHallShrewsbury"), Some("Old Market Hall")),
    ("theregentchristchurch", UkRoster("RegentChristchurch"), None),
    ("townereastbourne", UkRoster("TownerEastbourneCinema"), None),
    ("tricycle", UkRoster("KilnKilburn"), None),
    ("barbicancentre", UkRoster("BarbicanLondonCinema1"), None),
    ("jw3", UkRoster("Jw3Hampstead"), None),
    ("riversidestudios", UkRoster("RiversideStudiosHammersmith"), None),
    ("selladoor", UkRoster("KeyTheatrePeterborough"), Some("Key Theatre Peterborough")),
    ("lighthousepoole", UkRoster("LighthousePoole"), None),
    ("uckfieldpicturehouse", UkRoster("PictureHouseUckfield"), None),
    ("beamhertford", UkRoster("BEAMHertfordTheatre"), None),
    ("campuswest", UkRoster("TheCinemaCampusWest"), None),
    ("dukeslancaster", UkRoster("TheDukesLancaster"), None),
    ("dundeeca", UkRoster("DundeeContemporaryArtsDCA"), None),
    ("tynesidecinema", UkRoster("TynesideNewcastle"), None),
    ("warwickartscentre", UkRoster("WarwickArtsCentreCoventry"), None),
    ("showroomworkstation", UkRoster("ShowroomSheffield"), None),
    ("theploughartscentre", UkRoster("PloughArtsCentreTorrington"), None)
  )

  protected def client(venue: (String, Cinema, Option[String])): String = venue._1
  protected def cinema(venue: (String, Cinema, Option[String])): Cinema = venue._2
  protected def fetch(venue: (String, Cinema, Option[String]), http: HttpFetch, today: LocalDate): Seq[CinemaMovie] = {
    val (client, cinema, hall) = venue
    new SpektrixClient(http, client, cinema, today, hall).fetch()
  }

  def main(args: Array[String]): Unit = measure(args, new RealHttpFetch())
}

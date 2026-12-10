package services.cinemas.uk

import clients.tools.FakeHttpFetch
import models.{FlicksCinemaSlug, UkRoster}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.charset.StandardCharsets
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.common.BoxOfficeTheaterId

/** Every UK venue's sources, read from `generated/uk-sources/sources.tsv` (`data/uk/scripts/generate_roster.py`)
 *  through [[UkFeed.parse]] into [[UkSourcesData]]. */
class UkSourcesDataSpec extends AnyFlatSpec with Matchers {

  "UkSourcesData" should "read exactly as the generated Scala did: every venue's primary and fallback, in scrape order" in {
    // UkSourcesData.scala became a table under generated/ (2026-11-12). This digest is of the dump
    // below as the generated Scala gave it; it moves only when roster.json does, so regenerate it
    // then (the failure prints the new dump's digest).
    val dump = UkSourcesData.venues.map { v =>
      val c = v.cinema
      s"SRC $c|${c.displayName}|${c.pillName}|${c.opening}|${c.hashCode}|${c.slug}|${v.primary}|${v.flicksFallback}"
    }.mkString("\n")
    val digest = java.security.MessageDigest.getInstance("SHA-256").digest(dump.getBytes(StandardCharsets.UTF_8))
    digest.map("%02x".format(_)).mkString shouldBe "9a85750f3dc4e091a2d3e3d2e758ebd553456283675ad8db29c982fdb18d9773"
  }

  it should "hold the roster's own venue instances, each once" in {
    UkSourcesData.venues.map(_.cinema) should contain theSameElementsInOrderAs UkRoster.all
    UkSourcesData.venues.find(_.cinema eq UkRoster("JunctionGoole")).map(_.primary) shouldBe
      Some(UkFeed.Spektrix("junctiongoole", None))
  }

  it should "scrape the venues moved off the retired flicks.co.uk from their own sources (2026-12-06)" in {
    def primary(venue: String) = UkSourcesData.venues.find(_.cinema eq UkRoster(venue)).map(_.primary)
    val veezi = "https://ticketing.eu.veezi.com"
    primary("LonsdaleCityCinemaAnnan") shouldBe Some(UkFeed.Savoy("https://annancinema.co.uk/LonsdaleAnnan.dll/"))
    primary("StudioCinemaDunoon") shouldBe Some(UkFeed.SavoyBoxOffice("https://studiocinema.savoysystems.co.uk/StudioCinema.dll/"))
    primary("PalaceCinemasIsleOfMan") shouldBe Some(UkFeed.VeeziSessions(veezi, "njvxyxv49n49mrr4xgetqrpfrw"))
    primary("CurzonCinemaSeaContainersMondrian") shouldBe Some(UkFeed.VeeziSessions(veezi, "2nCgk/HqU0+U8Yyr8O2GXA=="))
    primary("MalvernTheatres") shouldBe Some(UkFeed.EventsCalendarCinema("https://www.visitthemalverns.org", Some("cinema")))
    primary("AdamSmithTheatreKirkcaldy") shouldBe Some(UkFeed.Spektrix("onfife", Some("Adam Smith Theatre")))
    primary("WaterfrontGreenock") shouldBe Some(UkFeed.GatsbyBoxOffice("https://www.waterfrontcinema.co.uk", BoxOfficeTheaterId("X077J")))
    primary("LeatherheadTheatreCinemaLeatherhead") shouldBe Some(UkFeed.EventsCalendarCinema("https://theleatherheadtheatre.com", Some("cinema")))
    primary("TivoliTheatreWimborne") shouldBe Some(UkFeed.TivoliWimborne("https://www.tivoliwimborne.co.uk"))
    primary("PavilionCinemaWhitby") shouldBe Some(UkFeed.WhitbyPavilion("https://whitbypavilion.co.uk"))
    primary("UltimatePicturePalaceOxford") shouldBe Some(UkFeed.UltimatePicturePalace("https://uppcinema.com"))
    primary("NorthamptonFilmhouse") shouldBe Some(UkFeed.NorthamptonFilmhouse("https://northamptonfilmhouse.com"))
    primary("GulbenkianTheatre") shouldBe Some(UkFeed.Gulbenkian("https://thegulbenkian.co.uk"))
    primary("KinoGlenrothes") shouldBe Some(UkFeed.VeeziSessions(veezi, "v4aqhfweg8a2b2d6wkn88y3a6g"))
  }

  it should "read the Connaught Worthing and Newbury Corn Exchange by their box office's filing: arts centres whose programme is mostly no film (prod 2026-12-07: 220 and 201 listings)" in {
    // Both were wired as `spektrixCinema`, the whole programme of a client that is itself a cinema, so every stage show, workshop and
    // class of the arts centre was listed as a film. The recorded captures of 2026-12-05 are those clients' real answers.
    def listed(venue: String) = UkSourcesData.venues.find(_.cinema eq UkRoster(venue)).map(_.primary) match {
      case Some(UkFeed.Spektrix(client, building, programme)) =>
        new SpektrixClient(new FakeHttpFetch("spektrix"), client, UkRoster(venue), java.time.LocalDate.of(2026, 12, 5), building, programme)
          .fetch().map(_.movie.title).toSet
      case other => fail(s"$venue is not a Spektrix client: $other")
    }
    val worthing = listed("ConnaughtTheatreStudioWorthing")
    worthing should have size 62
    worthing should contain allOf ("Die Hard", "NT: Hay Fever", "RB&O: Swan Lake", "Oxide Ghosts: The Brass Eye Tapes + Q&A")
    worthing should not contain ("A Christmas Carol")
    worthing should not contain ("Ticket Refund Protection")
    val newbury = listed("CornExchangeNewburyScreenOne")
    newbury should have size 33
    newbury should contain allOf ("Ebenezer (12A)", "National Theatre Live: Hay Fever (PG)", "RBO: Swan Lake")
    newbury.filter(t => t.contains("Carols") || t.contains("Youth Theatre") || t.contains("Dare to Dance")) shouldBe empty
  }

  "UkFeed.parse" should "build each kind from its arguments, a Spektrix building optional" in {
    UkFeed.parse("flicks", Seq("ilkley-cinema")) shouldBe UkFeed.Flicks(FlicksCinemaSlug("ilkley-cinema"))
    UkFeed.parse("savoyBoxOffice", Seq("https://x/X.dll/")) shouldBe UkFeed.SavoyBoxOffice("https://x/X.dll/")
    UkFeed.parse("spektrix", Seq("leeds", "Hyde Park Picture House")) shouldBe
      UkFeed.Spektrix("leeds", Some("Hyde Park Picture House"))
    UkFeed.parse("glitterfish", Seq("https://x.thelight.co.uk")) shouldBe UkFeed.Glitterfish("https://x.thelight.co.uk")
    UkFeed.parse("reelJacro", Seq("https://reelcinemas.co.uk/x")) shouldBe UkFeed.ReelJacro("https://reelcinemas.co.uk/x")
    UkFeed.parse("omniplex", Seq("https://x.omniplexcinemas.co.uk/x")) shouldBe UkFeed.Omniplex("https://x.omniplexcinemas.co.uk/x")
    UkFeed.parse("admitOneAdvance", Seq("https://x.reelcinemas.co.uk/x/whatson")) shouldBe UkFeed.AdmitOneAdvance("https://x.reelcinemas.co.uk/x/whatson")
    UkFeed.parse("admitOneAllFilms", Seq("https://x.example/whatson/all")) shouldBe UkFeed.AdmitOneAllFilms("https://x.example/whatson/all")
    UkFeed.parse("cinesync", Seq("https://www.x.co.uk")) shouldBe UkFeed.Cinesync("https://www.x.co.uk")
    UkFeed.parse("scottCinemas", Seq("https://x.scottcinemas.co.uk")) shouldBe UkFeed.ScottCinemas("https://x.scottcinemas.co.uk")
    UkFeed.parse("wtwCinemas", Seq("https://wtwcinemas.co.uk/x")) shouldBe UkFeed.WtwCinemas("https://wtwcinemas.co.uk/x")
    UkFeed.parse("jacroSite", Seq("https://eastcoastcinema.co.uk")) shouldBe UkFeed.JacroSite("https://eastcoastcinema.co.uk")
    UkFeed.parse("taposProgramme", Seq("https://www.rexelland.co.uk")) shouldBe UkFeed.TaposProgramme("https://www.rexelland.co.uk")
    UkFeed.parse("gwynHall", Seq("https://gwynhall.com")) shouldBe UkFeed.GwynHall("https://gwynhall.com")
    UkFeed.parse("lewesDepot", Seq("https://lewesdepot.org")) shouldBe UkFeed.LewesDepot("https://lewesdepot.org")
    UkFeed.parse("holyheadCinema", Seq("https://www.holyheadcinema.co.uk")) shouldBe UkFeed.HolyheadCinema("https://www.holyheadcinema.co.uk")
    UkFeed.parse("bridlingtonForum", Seq("https://www.bridforum.com")) shouldBe UkFeed.BridlingtonForum("https://www.bridforum.com")
    UkFeed.parse("veeziSessions", Seq("https://ticketing.eu.veezi.com", "a,b")) shouldBe UkFeed.VeeziSessions("https://ticketing.eu.veezi.com", "a,b")
    UkFeed.parse("tivoliWimborne", Seq("https://x.example")) shouldBe UkFeed.TivoliWimborne("https://x.example")
    UkFeed.parse("whitbyPavilion", Seq("https://x.example")) shouldBe UkFeed.WhitbyPavilion("https://x.example")
    UkFeed.parse("uppCinema", Seq("https://x.example")) shouldBe UkFeed.UltimatePicturePalace("https://x.example")
    UkFeed.parse("northamptonFilmhouse", Seq("https://x.example")) shouldBe UkFeed.NorthamptonFilmhouse("https://x.example")
    UkFeed.parse("gulbenkian", Seq("https://x.example")) shouldBe UkFeed.Gulbenkian("https://x.example")
    UkFeed.parse("eventsCalendarCinema", Seq("https://totnescinema.co.uk/03")) shouldBe UkFeed.EventsCalendarCinema("https://totnescinema.co.uk/03")
    UkFeed.parse("eventsCalendarCinema", Seq("https://www.visitthemalverns.org", "cinema")) shouldBe UkFeed.EventsCalendarCinema("https://www.visitthemalverns.org", Some("cinema"))
    UkFeed.parse("gatsbyBoxOffice", Seq("https://www.waterfrontcinema.co.uk", "X077J")) shouldBe UkFeed.GatsbyBoxOffice("https://www.waterfrontcinema.co.uk", BoxOfficeTheaterId("X077J"))
    UkFeed.parse("qftBelfast", Seq("https://queensfilmtheatre.com")) shouldBe UkFeed.QftBelfast("https://queensfilmtheatre.com")
    UkFeed.parse("admitOneDetails", Seq("https://brunswickmoviebowl.admit-one.eu")) shouldBe UkFeed.AdmitOneDetails("https://brunswickmoviebowl.admit-one.eu")
    UkFeed.parse("spektrixCinema", Seq("tynesidecinema")) shouldBe UkFeed.Spektrix("tynesidecinema", None, SpektrixClient.Programme.EveryEventAFilm)
    UkFeed.parse("ticketsolveLayout", Seq("davidleancinema", "David Lean Cinema")) shouldBe
      UkFeed.Ticketsolve("davidleancinema", TicketsolveClient.Programme.InLayout("David Lean Cinema"))
    UkFeed.parse("curzon", Seq("SOH1")) shouldBe UkFeed.Curzon(VistaSiteId("SOH1"))
    UkFeed.parse("indy", Seq("10", "https://www.jamjarcinema.com")) shouldBe UkFeed.Indy(IndySiteId("10"), "https://www.jamjarcinema.com")
    UkFeed.parse("admitOneLatinPanels", Seq("https://x.example/whatson")) shouldBe UkFeed.AdmitOneLatinPanels("https://x.example/whatson")
    UkFeed.parse("admitOneTimes", Seq("https://x.example/whatson/all")) shouldBe UkFeed.AdmitOneTimes("https://x.example/whatson/all")
    UkFeed.parse("kinoDigital", Seq("https://www.kinodigital.co.uk/x")) shouldBe UkFeed.KinoDigital("https://www.kinodigital.co.uk/x")
    UkFeed.parse("stamfordArts", Seq("https://www.stamfordartscentre.com")) shouldBe UkFeed.StamfordArts("https://www.stamfordartscentre.com")
    UkFeed.parse("capitolHorsham", Seq("https://www.thecapitolhorsham.com")) shouldBe UkFeed.CapitolHorsham("https://www.thecapitolhorsham.com")
    UkFeed.parse("saffronScreen", Seq("https://saffronscreen.com")) shouldBe UkFeed.SaffronScreen("https://saffronscreen.com")
    UkFeed.parse("castleCinema", Seq("https://castlesidcup.com")) shouldBe UkFeed.CastleCinema("https://castlesidcup.com")
    UkFeed.parse("electricCinema", Seq("603", "https://www.electriccinema.co.uk")) shouldBe UkFeed.ElectricCinema(ElectricCinemaId("603"), "https://www.electriccinema.co.uk")
    UkFeed.parse("sjtScarborough", Seq("https://sjt.uk.com")) shouldBe UkFeed.SjtScarborough("https://sjt.uk.com")
    UkFeed.parse("diaryProgramme", Seq("https://starandshadow.org.uk")) shouldBe UkFeed.DiaryProgramme("https://starandshadow.org.uk")
    UkFeed.parse("wixEventsCinema", Seq("https://www.empiresandwich.co.uk")) shouldBe UkFeed.WixEventsCinema("https://www.empiresandwich.co.uk")
    UkFeed.parse("wooCommerceCinema", Seq("https://northbayplayhouse.co.uk")) shouldBe UkFeed.WooCommerceCinema("https://northbayplayhouse.co.uk")
    UkFeed.parse("fullarton", Seq("https://thefullarton.co.uk")) shouldBe UkFeed.Fullarton("https://thefullarton.co.uk")
    UkFeed.parse("squarespaceCinema", Seq("https://rbcfilmtheatre.co.uk", "/all-listings")) shouldBe UkFeed.SquarespaceCinema("https://rbcfilmtheatre.co.uk", "/all-listings")
    UkFeed.parse("leighFilmFactory", Seq("https://www.leighfilmfactory.com")) shouldBe UkFeed.LeighFilmFactory("https://www.leighfilmfactory.com")
    UkFeed.parse("sherborneCinema", Seq("https://www.sherbornecinema.co.uk")) shouldBe UkFeed.SherborneCinema("https://www.sherbornecinema.co.uk")
    UkFeed.parse("peckhamplex", Seq("https://www.peckhamplex.london")) shouldBe UkFeed.Peckhamplex("https://www.peckhamplex.london")
    UkFeed.parse("nickelLondon", Seq("https://thenickel.co.uk")) shouldBe UkFeed.NickelLondon("https://thenickel.co.uk")
    UkFeed.parse("imc", Seq("https://imc.ie/Schedule/X")) shouldBe UkFeed.Imc("https://imc.ie/Schedule/X")
    UkFeed.parse("quadDerby", Seq.empty) shouldBe UkFeed.QuadDerby
  }

  "Every Curzon venue" should "name a site of Curzon's captured Vista ocapi roster, as a chain" in {
    val roster = CurzonParser.parseSites(clients.tools.FixtureFile.read("test/resources/fixtures/curzon/digital-api.curzon.com/ocapi/v1/sites.json")).map(_.id)
    val curzon = UkSourcesData.venues.collect { case UkVenueSources(_, feed: UkFeed.Curzon, _) => feed }
    curzon should have size 14
    curzon.map(_.id).distinct should have size 14
    curzon.map(_.id).foreach(roster should contain (_))
    all(curzon.map(_.chain)) shouldBe true
  }

  it should "refuse an unknown kind, or arguments its kind does not take" in {
    the[IllegalArgumentException] thrownBy UkFeed.parse("regal", Seq("1")) should have message "no UK feed regal(1)"
    an[IllegalArgumentException] should be thrownBy UkFeed.parse("odeon", Seq.empty)
    an[IllegalArgumentException] should be thrownBy UkFeed.parse("bfiSouthbank", Seq("extra"))
  }
}

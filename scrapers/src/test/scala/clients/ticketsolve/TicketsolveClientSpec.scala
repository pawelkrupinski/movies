package clients.ticketsolve

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.OptionValues
import clients.tools.{FakeHttpFetch, FixtureFile}
import models.UkRoster
import services.cinemas.UnreadLedger.unreadLedger
import services.cinemas.uk.TicketsolveClient

import java.time.{LocalDate, LocalDateTime}

/** Replays 2026-10-12 captures of every rostered Ticketsolve feed (`WriteTicketsolve --record`),
 *  `<client>.ticketsolve.com/shows.xml`: Mwldan, the Nerve Centre, Pocklington, Watershed,
 *  Chapter, Theatr Colwyn, Pontardawe, Neuadd Dwyfor and Number 8.
 *
 *  Theatr Mwldan's three screens and the Nerve Centre's cinema had no showtime from
 *  Flicks, their only source; both box offices publish the whole programme as XML. */
class TicketsolveClientSpec extends AnyFlatSpec with Matchers with OptionValues {

  private val today = LocalDate.of(2026, 10, 12)
  private def scrape(client: String, cinema: models.Cinema, on: LocalDate = today) =
    new TicketsolveClient(new FakeHttpFetch("ticketsolve"), client, cinema, on).fetch()

  private val mwldan  = scrape("mwldan", UkRoster("TheatrMwldanCardigan"))
  private val byTitle = mwldan.map(cm => cm.movie.title -> cm).toMap

  "TicketsolveClient.fetch" should "read Theatr Mwldan's whole cinema programme off the feed" in {
    mwldan.size shouldBe 46
    mwldan.flatMap(_.showtimes).size shouldBe 238
    mwldan.map(_.cinema).toSet shouldBe Set(UkRoster("TheatrMwldanCardigan"))
    mwldan.flatMap(_.showtimes).map(_.dateTime.toLocalDate).max shouldBe LocalDate.of(2027, 6, 12)
  }

  it should "read each screening's local time, screen and booking link, once though the feed repeats it per venue" in {
    val film = byTitle("Forgotten Island")
    film.showtimes.take(3).map(s => (s.dateTime, s.room.value)) shouldBe Seq(
      LocalDateTime.of(2026, 10, 16, 18, 45) -> "Mwldan 1",
      LocalDateTime.of(2026, 10, 17, 13, 30) -> "Mwldan 1",
      LocalDateTime.of(2026, 10, 17, 16, 15) -> "Mwldan 1")
    film.showtimes.head.bookingUrl.value shouldBe "https://mwldan.ticketsolve.com/shows/873688734/events/129693858/seats"
    film.showtimes.map(_.dateTime).distinct should have size film.showtimes.size.toLong
    film.externalIds shouldBe Map("ticketsolve" -> "873688734")
    film.posterUrl.value should startWith ("https://d235gwso45fsgz.cloudfront.net/as-assets/variants/jn91ef78ydozznx28h3xb3gse2qo/")
  }

  it should "lift the certificate the box office appends to the title into the age rating" in {
    val film = byTitle("Forgotten Island")
    film.ageRating shouldBe Some("PG")
    film.movie.rawTitle shouldBe Some("Forgotten Island (PG)")
    // "(12A tbc)" is still a 12A.
    byTitle("Avengers: Doomsday").ageRating shouldBe Some("12A")
  }

  // Watershed tails the certificate with a short box-office code: "Fatherland (12A) S",
  // "(12A) PS", "(18) CTBA" — 18 of its shows. Left on, the title searched TMDB as "Fatherland (12A) S".
  it should "lift a certificate that a short box-office code follows" in {
    val watershed = scrape("watershed", UkRoster("WatershedBristol")).map(cm => cm.movie.title -> cm).toMap
    watershed.get("Fatherland").value.ageRating shouldBe Some("12A")
    watershed.get("Golden Boy").value.ageRating shouldBe Some("18")
    watershed.keySet.filter(_.matches(""".*\((U|PG|12A?|15|18)\b.*""")) shouldBe empty
  }

  // Mwldan files every film as "Cinema 2D / Sinema 2D" and flags its subtitled screenings one event at a time,
  // in the event's own `<event_attribute>`; Watershed says it in the event's `<comment>` ("This screening has
  // descriptive subtitles"). Only the category was read, so none of them was badged subtitled.
  it should "badge a screening subtitled when its own event says so, not the whole film" in {
    def formats(film: Iterable[models.CinemaMovie], title: String) =
      film.find(_.movie.title == title).value.showtimes.map(s => s.dateTime -> s.format)
    formats(mwldan, "The Uprising") should contain (LocalDateTime.of(2026, 10, 13, 18, 45) -> List("SUB"))
    formats(mwldan, "The Uprising").count(_._2.nonEmpty) shouldBe 1
    formats(mwldan, "Klara And The Sun") should contain (LocalDateTime.of(2026, 11, 10, 19, 0) -> List("SUB")) // "subtitled"
    val watershed = scrape("watershed", UkRoster("WatershedBristol"))
    formats(watershed, "Arrietty") should contain (LocalDateTime.of(2026, 10, 16, 14, 30) -> List("SUB"))
    formats(watershed, "Tenzing") should contain (LocalDateTime.of(2026, 10, 16, 17, 10) -> Nil) // no comment at all
  }

  it should "keep the relays filed under a broadcast category, but not the gigs filed as live" in {
    // All 27 "Live Broadcast Events" shows are relays (NT Live, Royal Ballet & Opera, Met Opera,
    // Exhibition on Screen); Clwb Mwldan's club nights are filed under "Live TM / TM Byw".
    byTitle("Royal Ballet & Opera: Manon").ageRating shouldBe Some("15")
    byTitle.keySet should contain allOf ("National Theatre Live: Hay Fever", "Exhibition On Screen - Monet")
    mwldan.map(_.movie.title).filter(_.startsWith("Clwb Mwldan")) shouldBe empty
  }

  it should "keep the film society's screenings, filed under its acronym" in {
    // "TMFS / CFFTM" — Theatr Mwldan Film Society / Cymdeithas Ffilm — names no film word:
    // Pálfi's "Hen" (2026) and Hadi's "The President's Cake" (2025), one screening each.
    byTitle("Hen").showtimes.map(_.dateTime) shouldBe Seq(LocalDateTime.of(2026, 10, 25, 18, 30))
    byTitle("Hen").ageRating shouldBe Some("15")
    byTitle.keySet should contain ("The President's Cake")
    // The negative control: its gigs ("Live TM / TM Byw") stay out.
    byTitle.keySet.filter(t => t.startsWith("Clwb Mwldan") || t.startsWith("Cardi Bach") || t.startsWith("Sandro Ford")) shouldBe empty
  }

  it should "drop screenings before today" in {
    val later = scrape("mwldan", UkRoster("TheatrMwldanCardigan"), LocalDate.of(2026, 10, 17))
    later.flatMap(_.showtimes).map(_.dateTime.toLocalDate).min shouldBe LocalDate.of(2026, 10, 17)
  }

  "A multi-arts Ticketsolve client" should "keep only what it files as film, not its gigs, comedy or film courses" in {
    val nerve = scrape("nervecentre", UkRoster("NerveCentreLondonderry"))
    nerve.size shouldBe 14
    val titles = nerve.map(_.movie.title)
    titles should contain allOf ("Corpse Bride", "The Shining (Extended Cut)")
    titles should not contain "Bell X1 | Good Bones Tour 2026"
    // "BFI Film Academy" files online masterclasses, not screenings.
    titles.filter(_.contains("Masterclass")) shouldBe empty
    nerve.find(_.movie.title == "Corpse Bride").value.showtimes.map(s => (s.dateTime, s.room)) should contain (
      LocalDateTime.of(2026, 10, 30, 14, 0) -> Some("Cinema One"))
  }

  private def titles(client: String, cinema: models.Cinema) = scrape(client, cinema).map(_.movie.title).toSet

  "Each client's own filing" should "keep its films and relays, and none of its gigs, talks, workshops or seat sponsorships" in {
    val chapter = titles("chapter", UkRoster("ChapterCardiff"))
    chapter should have size 40
    chapter should contain ("BFI London Film Festival 2026: The Debut")
    chapter should not contain "Drones Comedy Club"                            // "Events"
    chapter should not contain "Tara Clerkin Trio + support from ZIEGENKITZ"   // "Music"

    val pontardawe = titles("pontardaweartscentre", UkRoster("PontardaweArtsCentre"))
    pontardawe should have size 20
    pontardawe should contain ("Kendal Mountain Film Festival 27")
    pontardawe should not contain "Lindisfarne"                                                         // "Music"
    pontardawe should not contain "Christmas Wreath Making Class with Master Florist Jonathan Lloyd-Davies" // "Workshops"

    val dwyfor = titles("neuadddwyfor", UkRoster("NeuaddDwyforPwllheli"))
    dwyfor should have size 18
    dwyfor should contain ("NT Live: The Misanthrope") // "Darllediad Byw / Live Broadcast"
    dwyfor should not contain "TOM MEIGHAN - RAW 26"   // uncategorised, and no certificate
    dwyfor.filter(_.startsWith("Diod a Dylunio")) shouldBe empty // "Gweithdy / Workshop"

    val number8 = titles("number8", UkRoster("Number8Pershore"))
    number8 should have size 29
    number8 should contain ("Royal Opera: Carmen")                      // "Event Cinema"
    number8 should not contain "King Pleasure and the Biscuit Boys"     // "Live Event"
    number8.filter(_.startsWith("Pop Up Painting")) shouldBe empty      // "Adult Workshops"
    number8.filter(_.startsWith("Number 8 Quiz")) shouldBe empty        // "Foyer Event"

    titles("pocklingtonartscentre", UkRoster("PocklingtonArtsCentre")) should not contain "Seat Sponsorship" // uncategorised

    val watershed = titles("watershed", UkRoster("WatershedBristol"))
    watershed.filter(_.startsWith("Golden Boy")) should not be empty           // "Event Cinema"
    watershed.filter(_.startsWith("Seat Sponsorship")) shouldBe empty          // "Seat Sponsorship"
    watershed should not contain "The Knot Makers"                             // "Lunchtime Talk"
    watershed should not contain "Make Shift - Come Unstuck Sessions"          // "Workshop"
  }

  it should "keep a relay filed as recorded live" in {
    // Theatr Colwyn files the National Theatre relay as "Recorded Live".
    titles("theatrcolwyn", UkRoster("TheatrColwyn")) should contain ("NT Live: Golden Boy")
  }

  it should "not read a stage show as film for a film word used of its genre" in {
    // "Movie musicals": a touring song-and-dance show of film songs, with a live cast.
    val colwyn = titles("theatrcolwyn", UkRoster("TheatrColwyn"))
    colwyn should not contain "Epic Movie Musicals"
    colwyn should contain ("Grease (Sing-a-long)") // the film itself, filed as "Film"
  }

  it should "keep what the box office reports to Comscore as film, whatever its category" in {
    // Theatr Colwyn tags its films and relays "reports_comscorefilm" (Neuadd Dwyfor: "comscore"),
    // the Disney Junior screenings under "Children & Family" and the Paris ballet relays under "Ballet".
    val colwyn = titles("theatrcolwyn", UkRoster("TheatrColwyn"))
    colwyn should contain allOf ("Disney Junior Cinema Club 2026", "Opéra de Paris Ballet Season - La Bayadère")
    // Negative controls in the same categories, untagged: a live bubble show and a dance school's Nutcracker.
    colwyn should not contain "The Bubble Wizard's Giant Bubble Show"
    colwyn should not contain "Step One's The Nutcracker"
    colwyn should have size 10
  }

  it should "keep an uncategorised show that carries a film certificate" in {
    // Watershed leaves two previews uncategorised; its other uncategorised shows carry no certificate.
    val watershed = titles("watershed", UkRoster("WatershedBristol"))
    watershed should contain allOf ("Preview: The Debut", "Preview: All Rivers Spill Their Stories to the Sea + director Q&A")
    watershed should not contain "Spooky Family Creative Technology Workshop"
    watershed should not contain "Supporters Evening 2026"
    watershed should not contain "Spike Island x Watershed: 2026 Film London Jarman Award"
    watershed should have size 57
  }

  "TicketsolveClient.parse" should "not read a venue's age limit on an uncategorised show as a film certificate" in {
    // Mwldan's own "Clwb Mwldan: Sonic Sounds (18+)" club night, as its recorded feed holds it (show 873691292), its
    // category blanked: no feed has billed an uncategorised one yet, and so filed it would be no film.
    val recorded = FixtureFile.read("test/resources/fixtures/ticketsolve/mwldan.ticketsolve.com/shows.xml")
    val from     = recorded.indexOf("<show id=\"873691292\">")
    val show     = recorded.substring(from, recorded.indexOf("</show>", from) + "</show>".length)
      .replaceAll("(?s)<event_category>.*?</event_category>", "<event_category></event_category>")
    val feed     = s"<venues><venue><shows>$show</shows></venue></venues>"
    TicketsolveClient.parse(feed, UkRoster("TheatrMwldanCardigan"), today) shouldBe empty
    TicketsolveClient.parse(feed.replace("(18+)", "(18)"), UkRoster("TheatrMwldanCardigan"), today).map(_.movie.title) shouldBe
      Seq("Clwb Mwldan: Sonic Sounds")
  }

  it should "refuse a page that is no feed rather than call it an empty programme" in {
    an[IllegalArgumentException] should be thrownBy
      TicketsolveClient.parse("<html><body>Maintenance</body></html>", UkRoster("TheatrMwldanCardigan"), today)
  }

  // 2026-12-03 captures of three more rostered feeds (whole shows removed, nothing else altered): Watersmeet files its films as "Film" beside tribute acts and children's shows, The Watermark Ivybridge as "Cinema" /
  // "Event Cinema: Theatre" beside live music, Galeri Caernarfon as "Sinema" beside art and workshops.
  private val onDec3 = LocalDate.of(2026, 12, 3)
  private def films(client: String, venue: String) = scrape(client, UkRoster(venue), onDec3)

  "The venues wired from their Ticketsolve feed" should "keep each client's own film filing and drop its tribute acts, children's shows, music and workshops" in {
    val watersmeet = films("watersmeet-tickets", "Watersmeet")
    watersmeet should have size 8
    watersmeet.flatMap(_.showtimes) should have size 14
    watersmeet.map(_.movie.title.toLowerCase(java.util.Locale.ROOT)) should contain allOf ("die hard", "elf")
    val watermark = films("ivybridgewatermark", "TheWatermarkIvybridge")
    watermark should have size 8
    watermark.flatMap(_.showtimes) should have size 43
    val galeri = films("galericaernarfon", "GaleriCaenarfon")
    galeri should have size 8
    galeri.flatMap(_.showtimes) should have size 58
  }

  it should "read every date the feed prints, as the Mwldan client does, with the booking link of each screening" in {
    val watermark = films("ivybridgewatermark", "TheWatermarkIvybridge")
    watermark.flatMap(_.showtimes).map(_.dateTime.toLocalDate).min should be >= onDec3
    all(watermark.flatMap(_.showtimes).map(_.bookingUrl.value)) should startWith("https://ivybridgewatermark.ticketsolve.com/shows/")
  }

  // 2026-12-03 captures of two more rostered feeds (whole shows removed, nothing else altered): Aberystwyth Arts Centre files its films as
  // "Sinema/Cinema" beside music, theatre and dance; The Barn Banchory as "Film", "Live Screening" and "Recorded Screening" beside workshops and music.
  it should "read Aberystwyth Arts Centre's and The Barn Banchory's films by their own filing, to the last day each feed prints" in {
    val aberystwyth = films("aberystwythartscentre-tickets", "AberystwythArtsCentre")
    aberystwyth should have size 33
    aberystwyth.flatMap(_.showtimes).map(_.dateTime.toLocalDate).max should be > LocalDate.of(2027, 1, 1)
    val barn = films("thebarnarts", "TheBarnBanchory")
    barn should have size 12
    barn.flatMap(_.showtimes).map(_.dateTime.toLocalDate).max should be > onDec3
  }

  // Each client names its properties as it likes ("YouTube", "Trailer", "video", "Rhaglun/Trailer"), so a trailer is the
  // property whose value is a YouTube link; a certificate property says the age where the title does not.
  it should "carry the trailer a show's property links, whatever the client names it" in {
    byTitle("Forgotten Island").trailerUrl shouldBe Some("https://www.youtube.com/watch?v=f7mFVeWnVLw")
    scrape("chapter", UkRoster("ChapterCardiff")).find(_.movie.title == "Verity").value.trailerUrl shouldBe Some("https://www.youtube.com/watch?v=xdPMKhjMSFs")
    scrape("pontardaweartscentre", UkRoster("PontardaweArtsCentre")).find(_.movie.title == "Sense and Sensibility").value.trailerUrl shouldBe
      Some("https://www.youtube.com/watch?v=mcrwcvad84U&t=2s")
  }

  it should "take the age rating from a certificate property where the title carries none" in {
    scrape("pocklingtonartscentre", UkRoster("PocklingtonArtsCentre")).find(_.movie.title == "Pressure").value.ageRating shouldBe Some("PG")
    scrape("pontardaweartscentre", UkRoster("PontardaweArtsCentre")).find(_.movie.title == "Hadestown: The Musical").value.ageRating shouldBe Some("12A")
  }

  // 2026-12-05 captures of two feeds that file their films under no category: David Lean Cinema Croydon (a café's quiz night beside
  // the screen) and the Savoy Monmouth (a theatre's stage beside the screen), cut to the shows below.
  private val onDec5 = LocalDate.of(2026, 12, 5)
  private def inLayout(client: String, venue: String, layout: String) =
    new TicketsolveClient(new FakeHttpFetch("ticketsolve"), client, UkRoster(venue), onDec5, TicketsolveClient.Programme.InLayout(layout))
      .fetch().map(cm => cm.movie.title -> cm).toMap

  "A client that names its screen's seating layout" should "list only the shows booked in it, from the first day to the last" in {
    val croydon = inLayout("davidleancinema", "DavidLeanCinemaCroydon", "David Lean Cinema")
    croydon.keySet shouldBe Set("FATHERLAND", "HAIRSPRAY - RELAXED", "WHISTLE DOWN THE WIND", "WICKER", "WICKER - Babes-In-Arms Screening")
    croydon("WICKER").showtimes.map(_.dateTime) shouldBe Seq(
      LocalDateTime.of(2026, 12, 9, 17, 30), LocalDateTime.of(2026, 12, 10, 14, 0), LocalDateTime.of(2026, 12, 10, 19, 30))
    croydon("WICKER").showtimes.map(_.room.value).distinct shouldBe Seq("David Lean Cinema")
    croydon("WICKER - Babes-In-Arms Screening").showtimes.map(_.dateTime.toLocalDate) shouldBe Seq(LocalDate.of(2027, 1, 15))
    // the box office's own tags are not read as genres, its trailer property is the trailer
    croydon("FATHERLAND").trailerUrl.value should startWith ("https://www.youtube.com/")
    croydon("FATHERLAND").externalIds.keySet shouldBe Set("ticketsolve")
  }

  it should "leave a theatre's stage out of the Savoy Monmouth's programme" in {
    val monmouth = inLayout("monmouth-savoy", "SavoyTheatreMonmouth", "Unreserved Seating")
    monmouth.keySet should contain allOf ("A Talent For Murder", "Ebenezer", "Hexed")
    monmouth.keySet should not contain "Dick Whittington"
    monmouth.keySet should not contain "Alistair McGowan: Like Never Before"
    monmouth("Ebenezer").showtimes.head.dateTime shouldBe LocalDateTime.of(2026, 12, 18, 16, 30)
    monmouth("Ebenezer").posterUrl.value should startWith ("https://")
  }

  // A 2026-12-05 capture of the Guildhall Cinema Gloucester's feed, cut to four shows: each description opens on a credits
  // block -- the title heading, "Dir: … | countries | year | 106 mins", "Cast | …", or a relay's role list and creatives --
  // which the synopsis kept whole (CinemaSlotInvariants' synopsis-is-credits, run 47511710417).
  "A description that opens on a credits block" should "read the film's credits off it and keep only the prose as its synopsis" in {
    val guildhall = new TicketsolveClient(new FakeHttpFetch("ticketsolve"), "gloucesterguildhall", UkRoster("GuildhallCinemaGloucester"), onDec5)
      .fetch().map(cm => cm.movie.title -> cm).toMap
    val murder = guildhall("A TALENT FOR MURDER")
    murder.director shouldBe Seq("Anton Corbijn")
    murder.cast shouldBe Seq("Helen Mirren", "Alden Ehrenreich", "Olivia Cooke", "Juliet Stevenson")
    murder.movie.countries shouldBe Seq("UK", "USA", "Switzerland", "Italy")
    murder.movie.releaseYear shouldBe Some(2026)
    murder.movie.runtimeMinutes shouldBe Some(106)
    murder.synopsis.value should startWith ("Oscar winner Helen Mirren")
    val capra = guildhall("It's A Wonderful Life")
    (capra.director, capra.movie.releaseYear, capra.movie.runtimeMinutes) shouldBe (Seq("Frank Capra"), Some(1946), Some(130))
    capra.synopsis.value should startWith ("The quintessential Christmas film")
    // a relay's role list names no film credit, so the synopsis drops it and nothing is read as a cast
    guildhall("The Royal Opera: Tosca").synopsis.value should startWith ("Floria")
    guildhall("The Royal Opera: Tosca").cast shouldBe empty
    guildhall("The Royal Ballet: The Nutcracker (Revival)").synopsis.value should startWith ("At a cosy Christmas party")
  }
}

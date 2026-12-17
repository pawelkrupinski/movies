package services.identity

import models.{KinoMuza, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.vocabulary.Hit
import services.identity.measures.Listing
import tools.ThePoint.thePoint

/** [[NonFilmEvents]] on the titles that decided its rules: the events the unmatched clusters bill, and the films and
 *  relays whose titles read like one. */
class NonFilmEventsSpec extends AnyFlatSpec with Matchers {

  private def titled(title: String): Listing = FilmTable.listing(KinoMuza, title)

  "a listing" should "be an event when its title bills one no film database holds" in {
    thePoint {
      Map(
        "Koncert: Leszek Możdżer - solo"              -> "live event",
        "Spektakl teatralny \" brzydkie kaczątko \""  -> "live event",
        "Koncert jazzowy połączony z degustacją wina"  -> "live event",
        "Halloweenowy Maraton Horrorów"               -> "marathon",
        "Rawska \"Noc horrorów\"-edycja 2026"         -> "marathon",
        "Secret Screening - 12th October"             -> "mystery screening",
        "Scream Unseen (20 October)"                  -> "mystery screening",
        "$5 Secret Movie 10/5/26"                     -> "mystery screening",
        "League of Legends Worlds 26 | Finals in Cinema" -> "esports",
        "Fiu fiu milonga potancówka tangowa"          -> "class",
        "MEDYTACJE/NEUROJOGA"                         -> "class",
        "Slajdy podróżnicze: Francja południowa"      -> "class",
        "12. Splat!FilmFest | Karnet"                 -> "pass",
        "Keine Vorstellung(en)"                       -> "no screening",
        "Dziś nie gramy, wybierz inną datę."          -> "no screening",
        "Screen Hire - 2 Hours"                       -> "no screening",
        "Unrestricted View Horror Film Festival 2026: Opening Night" -> "programme slot",
        // the feeds' own language-neutral filter (DE Kino in der Lagerhalle, capture #232: no 2007 "Schöne Aussicht")
        "Schöne Aussicht - Die Slam Poetry & Songwriting Show - mit The Lake and the Wolf und Andreas Weber" -> "non-screening",
        "Melanie Raabe liest aus: Daisy"              -> "non-screening",
        // a reading billed first, the fields piped (DE Museum-Lichtspiele Tübingen, recording 3166: Wikidata asked for "Broder")
        "Lesung und Gespräch | Dörte Hansen moderiert von Ingrid Abeln | Broder" -> "non-screening"
      ).foreach { case (title, why) => withClue(title) { NonFilmEvents.of(titled(title)) shouldBe Some(why) } }
    }
  }

  it should "read a marathon by its genre or its night, never by one circuit's series name" in {
    // Alamo Drafthouse's "Dismember the Alamo" had a marker of its own; the model reads its city piece as the
    // venue's (CandidateScoring.namesOnlyItsVenue) and its year as the edition's, as any venue's own series
    thePoint {
      NonFilmEvents.of(titled("Dismember the Alamo 2026 - Brooklyn")) shouldBe None
    }
  }

  it should "not be one when it names a film beside the event, or a relay of cinema content" in {
    thePoint {
      Seq(
        "Reporterzy wolności - film i spotkanie z twórcami",       // a talk beside its film
        "SKRZYŻOWANIE - 50 na 51 - spotkanie z Janem Englertem",   // the film, its guest beside it
        "Okładka „Short Stories”",                                 // a venue's caption on a film
        "11. UFF - Teatr weteranów",                               // a festival's documentary
        "Balet z Opery Paryskiej 2026-2027: Bajadera",             // a house's season relay
        "ReTransmisje Met: Na żywo w HD - Così fan tutte",         // the Met's
        "Hauser symfonicznie z Royal Albert Hall",                 // a concert film
        "André Rieu: Niech żyje Maastricht. Letni koncert 2026",   // event cinema
        "DYRYGENT - POŁĄCZONY Z KONCERTEM MUZYKI NA ŻYWO",          // Wajda's film, a concert joined to its screening
        "Maraton",                                                 // a bare word may be a film's name
        "Tango"
      ).foreach(title => withClue(title) { NonFilmEvents.of(titled(title)) shouldBe None })
    }
  }

  it should "be a live show when it bills a performer live, at the venue, or a theatre company's staging" in {
    // DE, recording 38355584482: each took the film one piece of its title names — a 1999 short "Ausverkauft!" by the
    // sold-out tag, the 1951 "Follow the Sun" by the show's name, the 2019 film of the play the company stages
    def at(venue: String, title: String) = titled(title).copy(key = models.ListingKey.Published(venue, title, None, Nil))
    thePoint {
      NonFilmEvents.of(at("Apollo Hannover", "Jan Logemann LIVE: Herr Logemann hebt ab! -AUSVERKAUFT!-")) shouldBe Some("live show")
      NonFilmEvents.of(at("Apollo Hannover", "Jan Preuß LIVE")) shouldBe Some("live show")
      NonFilmEvents.of(at("Beluga Kino", "HELMUT ZIERL - live im Beluga Kino - FOLLOW THE SUN - Der Sommer meines Lebens")) shouldBe Some("live show")
      NonFilmEvents.of(at("Kino in der Lagerhalle", "Gut gegen Nordwind - Thiele-Neumann-Theater")) shouldBe Some("theatre company")
      // what stays cinema: a concert relayed "live im Kino" names no venue, a house's relay and live music to a film are
      // the screening's, a performer's concert film is billed "live in/at", and a cinema's own name is no company's
      Seq("Helene Fischer - Live im Kino", "RBO Live 2026/27: Götterdämmerung (Royal Opera)", "NT Live: All My Sons",
        "Stray Kids World Tour <RUN IT> LIVE VIEWING", "Hungarian Rhapsody: Queen - Live In Budapest", "SPECIAL: Music for Cinemas: NADJA Live Score",
        "STUMMFILM-PROGRAMM: ZIRKUS UND JAHRMARKT MIT LIVE-MUSIK", "Das Boot - Filmtheater", "Live and Let Die", "Live by Night",
        "Theater of Blood").foreach(title => withClue(title) { NonFilmEvents.of(at("Beluga Kino", title)) shouldBe None })
    }
  }

  it should "not be one when it states a film's record — a director and a year — whatever its title says" in {
    thePoint {
      NonFilmEvents.of(titled("Koncert").copy(directors = Seq("Michał Rosa"), year = Some(2009))) shouldBe None
      NonFilmEvents.of(titled("Koncert").copy(year = Some(2009))) shouldBe Some("live event")
    }
  }

  it should "be an event when it bills a series' episodes, a franchise marathon, a gaming session or a panto" in {
    // the 2026-11-13 corpus audit's film-less events, each left unmatched and counted as a miss
    thePoint {
      Map(
        "Heated Rivalry: Season 01 - Epi 05 & 06"      -> "tv episodes",
        "Heated Rivalry: Season 1 Marathon"            -> "tv episodes",
        "Maraton Diuny"                                -> "franchise marathon",
        "Maraton Saga Zmierzch"                        -> "franchise marathon",
        "The Hunger Games Marathon"                    -> "franchise marathon",
        // the corpora's franchise marathons, 2026-11-15 (the local prod mirror)
        "Twilight Saga Marathon"                       -> "franchise marathon",
        "Die Tribute von Panem - Marathon"             -> "franchise marathon",
        "Der Herr der Ringe Extended Edition Marathon" -> "franchise marathon",
        "Gaming im Kino - 3 Stunden"                   -> "gaming",
        "Gaming im Lumos"                              -> "gaming",
        "CBeebies Panto 2026: Treasure Island"         -> "panto",
        "The CBeebies Panto 2026: Treasure Island"     -> "panto",
        "CBeebies Panto Treasure Island – Sensory Friendly Screening" -> "panto"
      ).foreach { case (title, why) => withClue(title) { NonFilmEvents.of(titled(title)) shouldBe Some(why) } }
      // one film's marathon screening (judged right), a house's season, a series' film
      Seq("Inna Mamusia - maraton", "RBO Cinema Season 2026-27: La Fanciulla Del West", "Marathon Man", "Świąteczna zabawa z Peppą")
        .foreach(title => withClue(title) { NonFilmEvents.of(titled(title)) shouldBe None })
      // no franchise's marathon: a marathon of a kind of film, each venue's own, and the films whose own title closes on the
      // word -- one name before it, an article, a subtitle (the unmatched captures' TMDB titles)
      Seq("Maraton Bajek", "Maraton Dla Dzieci", "Horror Movie Marathon", "Christmas Movie Marathon", "Samurai Marathon",
        "Autumn Marathon", "Brittany Runs a Marathon", "Spirit of the Marathon", "Kelton's Dark Corner 4: The Kelton Marathon")
        .foreach(title => withClue(title) { NonFilmEvents.of(titled(title)).filter(_ == "franchise marathon") shouldBe None })
    }
  }

  it should "read a title shaped as a franchise marathon as a film when its own search found a film of that very title" in {
    def hit(id: Int, title: String, original: Option[String] = None) = Hit(TmdbId(id), title, original, None, 1.0)
    def found(hits: Hit*): NonFilmEvents.FilmTitled = NonFilmEvents.titledBy(hits)
    // the 2017 documentary: TMDB's search for the billing holds a film titled so -- a film, its families asked
    thePoint {
      NonFilmEvents.of(titled("Skid Row Marathon"), found(hit(1, "Skid Row Marathon"), hit(2, "Skid Row"))) shouldBe None
      NonFilmEvents.of(titled("SKID ROW MARATHON"), found(hit(1, "Skid-Row Marathon"))) shouldBe None
      NonFilmEvents.of(titled("Skid Row Marathon"), found(hit(1, "Maraton Skid Row", Some("Skid Row Marathon")))) shouldBe None
      // nothing of that title found (or no search at hand): the franchise's night it reads as
      NonFilmEvents.of(titled("Skid Row Marathon")) shouldBe Some("franchise marathon")
      NonFilmEvents.of(titled("Skid Row Marathon"), found(hit(2, "Skid Row"))) shouldBe Some("franchise marathon")
      NonFilmEvents.of(titled("The Hunger Games Marathon"), found(hit(3, "The Hunger Games"), hit(4, "The Hunger Games: Catching Fire"))) shouldBe
        Some("franchise marathon")
      // the words before it name a franchise -- several films titled by them -- even where a record bears the whole title
      NonFilmEvents.of(titled("Twilight Saga Marathon"), found(hit(5, "Twilight Saga Marathon"), hit(6, "Twilight Saga: New Moon"),
        hit(7, "Twilight Saga: Eclipse"))) shouldBe Some("franchise marathon")
      NonFilmEvents.of(titled("Maraton Diuny"), found(hit(9, "Diuna"), hit(10, "Diuna: Część druga"))) shouldBe Some("franchise marathon")
      // the films still read as films whatever was found
      Seq("Samurai Marathon", "Brittany Runs a Marathon", "Spirit of the Marathon", "Kelton's Dark Corner 4: The Kelton Marathon")
        .foreach(title => withClue(title) { NonFilmEvents.of(titled(title), found(hit(11, title))).filter(_ == "franchise marathon") shouldBe None })
    }
  }

  "an event's billing" should "state its edition, episodes and session length as facts" in {
    def facts(title: String) = NonFilmEvents.facts(titled(title))
    thePoint {
      facts("League of Legends Worlds 26 | Finals in Cinema") shouldBe
        Some(NonFilmEvents.Facts("esports", Some(2026), None, None, Seq("league", "of", "legends", "worlds", "finals", "in", "cinema")))
      facts("League of Legends Worlds 2026 - Finals in Cinema").map(_.edition) shouldBe Some(Some(2026))
      // DE: "Worlds 2026" and "Worlds 26" billed apart as two films
      facts("League of Legends Worlds 2026 - Finals in Cinema").map(_.name) shouldBe facts("League of Legends Worlds 26 - Finals in Cinema").map(_.name)
      facts("CBeebies Panto 2026: Treasure Island") shouldBe Some(NonFilmEvents.Facts("panto", Some(2026), None, None, Seq("cbeebies", "panto", "treasure", "island")))
      facts("The CBeebies Panto 2026: Treasure Island").map(_.name) shouldBe facts("Cbeebies Panto: Treasure Island").map(_.name)
      facts("Heated Rivalry: Season 01 - Epi 05 & 06").flatMap(_.episodes) shouldBe Some("s1e5-6")
      facts("Heated Rivalry: Season 1 Marathon").flatMap(_.episodes) shouldBe Some("s1")
      facts("Gaming im Kino - 3 Stunden").flatMap(_.minutes) shouldBe Some(180)
      facts("Interstellar") shouldBe None
    }
  }

  it should "tell two events apart only by a fact both state otherwise" in {
    def facts(title: String) = NonFilmEvents.facts(titled(title)).get
    thePoint {
      facts("CBeebies Panto 2026: Treasure Island").apartFrom(facts("Cbeebies Panto: Treasure Island")) shouldBe false
      facts("League of Legends Worlds 26 | Finals in Cinema").apartFrom(facts("League Of Legends Worlds 26 - Finals In Cinema")) shouldBe false
      facts("League of Legends Worlds 26 | Finals in Cinema").apartFrom(facts("League of Legends Worlds 2025 - Finals in Cinema")) shouldBe true
      facts("Heated Rivalry: Season 01 - Epi 01 & 02").apartFrom(facts("Heated Rivalry: Season 01 - Epi 03 & 04")) shouldBe true
      facts("Heated Rivalry: Season 1 Marathon").apartFrom(facts("Heated Rivalry: Season 01 - Epi 03 & 04")) shouldBe true
      facts("Gaming im Kino - 3 Stunden").apartFrom(facts("Gaming im Kino - 4 Stunden")) shouldBe true
    }
  }

  it should "be film-less only of a kind no film record is: never a live show or a concert, which TMDB may hold" in {
    thePoint {
      NonFilmEvents.facts(titled("League of Legends Worlds 26 | Finals in Cinema")).map(_.filmless) shouldBe Some(true)
      NonFilmEvents.facts(titled("Secret Screening - 12th October")).map(_.filmless) shouldBe Some(true)
      // UK what-if 2026-11-13: tmdb 1711927 at Kavanagh Cinema Herne Bay, prod's take
      NonFilmEvents.facts(titled("Berliner Philharmoniker LIVE: New Year’s Eve Concert 2026")).exists(_.filmless) shouldBe false
      NonFilmEvents.facts(titled("Koncert: Leszek Możdżer - solo")).map(_.filmless) shouldBe Some(false)
    }
  }

  it should "be one production at many venues only of a kind billed alike everywhere, never a venue's own night" in {
    thePoint {
      NonFilmEvents.facts(titled("League of Legends Worlds 26 | Finals in Cinema")).map(_.distributed) shouldBe Some(true)
      NonFilmEvents.facts(titled("CBeebies Panto 2026: Treasure Island")).map(_.distributed) shouldBe Some(true)
      // FilmScheduleEndToEndSpec, 2026-11-13: two venues' "Maraton Horrorów" joined as one film when it was
      NonFilmEvents.facts(titled("Maraton Horrorów")).map(_.distributed) shouldBe Some(false)
      NonFilmEvents.facts(titled("Secret Screening - 12th October")).map(_.distributed) shouldBe Some(false)
    }
  }

  "a cluster" should "be an event only when every listing of it is" in {
    thePoint {
      NonFilmEvents.of(Seq(titled("Maraton Halloween"), titled("MARATON HALLOWEEN"))) shouldBe Some("marathon")
      NonFilmEvents.of(Seq(titled("Maraton Halloween"), titled("Halloween"))) shouldBe None
      NonFilmEvents.of(Nil) shouldBe None
    }
  }
}

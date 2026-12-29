package services.identity

import services.identity.measures.{Evidence, Film, ListingShape, MeasuredListing, SourceReliability, StageRelays}
import services.identity.vocabulary.ListingDating

import services.titles.billing.BillingParse

import models.KinoMuza
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.vocabulary.{CatalogueId, CatalogueSources, ScreeningDays}
import ratchets.testsupport.ThePoint.thePoint

/** The one reading of a listing's shape every rule shares ([[ListingShape]]): the predicates the agreement, posters,
 *  catalogue take, broadcast join and fill each used to define for themselves. */
class ListingShapeSpec extends AnyFlatSpec with Matchers {
  import FilmTable.listing

  "a listing's facts" should "be its venue's own unless a feed states them or it links a listings site's catalogue entry" in {
    val own = listing(KinoMuza, "NT Live: All My Sons", year = Some(2026))
    ListingShape.venueStated(own) shouldBe true
    // Flicks' film page linked as its page: the entry's claim, read onto it or not
    ListingShape.venueStated(own.copy(page = Some("https://www.flicks.us/movie/national-theatre-live-all-my-sons/"))) shouldBe false
    ListingShape.venueStated(own.copy(page = Some("https://www.flicks.us/movie/national-theatre-live-all-my-sons/"), facts = services.identity.measures.Listing.Facts.WithPage)) shouldBe false
    // a showtimes feed's catalogue id
    ListingShape.venueStated(own.copy(catalogueIds = Seq(CatalogueId(CatalogueSources.Webedia.source, "227420")))) shouldBe false
    // the venue's own page
    ListingShape.venueStated(own.copy(page = Some("https://kinomuza.pl/film/all-my-sons"))) shouldBe true
  }

  "a listing's backer in its title group" should "be its venue's name itself for the venue's own claim, a feed's entry joined to it" in {
    // held for every listing for the corpus's life: a venue's own claim costs no string of its own
    val own = listing(KinoMuza, "Karla")
    Backer(own.venue, SourceReliability.claimOf(own)) should be theSameInstanceAs own.venue
    // one feed entry listed at many venues is one source, its venue kept beside it
    val fed    = own.copy(catalogueIds = Seq(CatalogueId(CatalogueSources.Webedia.source, "1000023315")))
    val backer = Backer(fed.venue, SourceReliability.claimOf(fed))
    thePoint {
      Backer.venue(backer) shouldBe own.venue
      Backer.source(backer) shouldBe CatalogueId(CatalogueSources.Webedia.source, "1000023315").key
      Backer.source(Backer(own.venue, SourceReliability.claimOf(own))) shouldBe SourceReliability.claimOf(own)
    }
  }

  "a programme slot" should "be a festival's or season's banner and a slot of its programme, nothing else" in {
    BillingParse("Unrestricted View Horror Film Festival 2026: Opening Night").programmeSlot shouldBe Some("Opening Night")
    BillingParse("Festiwal Filmowy Kino Lato 2026: Gala otwarcia").programmeSlot shouldBe Some("Gala otwarcia")
    BillingParse("Fantasy Filmfest 2026 - Überraschungsfilm").programmeSlot shouldBe Some("Überraschungsfilm")
    BillingParse("Semana de Cine Fantástico | Sesión inaugural").programmeSlot shouldBe Some("Sesión inaugural")
    // a film's own title beside the slot is that film's screening
    BillingParse("Ars Independent Festival 2026: Gala otwarcia + \"Czarna godzina\"").programmeSlot shouldBe None
    // the bare slot is a film's title (Cassavetes' Opening Night), and a date is no festival's banner
    BillingParse("Opening Night").programmeSlot shouldBe None
    BillingParse("Secret Screening - 5th October").programmeSlot shouldBe None
    // a work under a festival's banner is the work
    BillingParse("Splat!FilmFest: The Taxidermist").programmeSlot shouldBe None
  }

  "a film festival billed by its own name" should "be the festival's whole programme, never a film its search finds" in {
    // DE (2026-10-13 suspect audit): the festival's own billing, which a feed linked to a 13-minute short and a 52-minute
    // documentary its search ranked first
    BillingParse("Alpen Film Festival 2026").billsAFilmFestival shouldBe true
    BillingParse("ALPEN FILM FESTIVAL 2026").billsAFilmFestival shouldBe true
    BillingParse("ALPENFILMFESTIVAL").billsAFilmFestival shouldBe true
    BillingParse("Free Ride Filmfestival").billsAFilmFestival shouldBe true
    BillingParse("FreerideFilmFestival 2026").billsAFilmFestival shouldBe true
    BillingParse("11. Festiwal Filmowy Kino Lato").billsAFilmFestival shouldBe true
    BillingParse("Festival de Cine de Sitges 2026").billsAFilmFestival shouldBe true
    // its touring edition's name after it
    BillingParse("FREERIDE FILMFESTIVAL 2026 CINEMA EDITION").billsAFilmFestival shouldBe true
    BillingParse("FreeRide Film Festival 2026 - CINEMA EDITION").billsAFilmFestival shouldBe true
    BillingParse("Fargo - Purbeck Film Festival").billsAFilmFestival shouldBe false
    BillingParse("Purbeck Film Festival - Fargo").billsAFilmFestival shouldBe false
    // a work under the festival's banner is the work, and a festival that is no film festival may be a film's name
    BillingParse("Alpen Film Festival 2026: Mont Blanc").billsAFilmFestival shouldBe false
    BillingParse("Splat!FilmFest: The Taxidermist").billsAFilmFestival shouldBe false
    BillingParse("Festival Express").billsAFilmFestival shouldBe false
    BillingParse("Festival").billsAFilmFestival shouldBe false
    BillingParse("The Festival").billsAFilmFestival shouldBe false
    // a sentence about a festival is a film's title: the short the feed linked Alpen Film Festival to
    BillingParse("How I Started A Film Festival").billsAFilmFestival shouldBe false
  }

  "a bare billing under a film festival's banner" should "name no catalogue film released ten years or more before its screenings" in {
    // DE Pornfilmfestival Berlin (recording 38713274617): "The more the merrier", a shorts programme, took Stevens' 1943
    // comedy at 39.1% on its bare title — as "Cyberfuck" took the 2026 film
    def billed(raw: String, year: Option[Int] = None, runtime: Option[Int] = None) =
      MeasuredListing(raw.split(": ").last, Some(raw), year = year, runtime = runtime, dating = ListingDating(screeningsSeason = Some(2026)))
    val merrier = Film("The More the Merrier", year = Some(1943))
    val cyber   = Film("Cyberfuck", year = Some(2026))
    ListingShape.festivalsCatalogueNamesake(billed("Pornfilmfestival: The more the merrier"), merrier) shouldBe true
    ListingShape.festivalsCatalogueNamesake(billed("Pornfilmfestival: Cyberfuck"), cyber) shouldBe false
    // a fact the venue states, a banner naming no film festival, or a festival named after the film: the film stands
    ListingShape.festivalsCatalogueNamesake(billed("Pornfilmfestival: The more the merrier", year = Some(1943)), merrier) shouldBe false
    ListingShape.festivalsCatalogueNamesake(billed("Pornfilmfestival: The more the merrier", runtime = Some(104)), merrier) shouldBe false
    ListingShape.festivalsCatalogueNamesake(billed("Kino Seniora: The more the merrier"), merrier) shouldBe false
    ListingShape.festivalsCatalogueNamesake(billed("The more the merrier - Purbeck Film Festival"), merrier) shouldBe false
    ListingShape.festivalsCatalogueNamesake(billed("Hackney Children's Film Fest: The more the merrier"), merrier) shouldBe true
    // a homage naming the film's director bills that film
    val praunheim = Film("Stadt der verlorenen Seelen", year = Some(1983), directors = Some(Seq("Rosa von Praunheim")))
    thePoint {
      ListingShape.festivalsCatalogueNamesake(billed("Pornfilmfestival: Hommage Rosa von Praunheim 2: Stadt der verlorenen Seelen"), praunheim) shouldBe false
      ListingShape.festivalsCatalogueNamesake(billed("Pornfilmfestival: Stadt der verlorenen Seelen"), praunheim) shouldBe true
    }
  }

  it should "name the newer of two namesakes no fact tells apart, never the older the ranking prefers" in {
    // DE Pornfilmfestival Berlin (recording 573): "The Dating Game" took Netflix's 2024 "Woman of the Hour" (TMDB's German
    // alternative title "The Dating Game") at 50.7% beside Violet Du Feng's 2025 documentary of that title
    def billed(raw: String, year: Option[Int] = None) =
      MeasuredListing(raw.split(": ").last, Some(raw), year = year, dating = ListingDating(screeningsSeason = Some(2026)))
    val hour   = Film("Woman of the Hour", year = Some(2024), directors = Some(Seq("Anna Kendrick")))
    val dating = Film("The Dating Game", year = Some(2025), directors = Some(Seq("Violet Du Feng")))
    ListingShape.festivalsOlderNamesake(billed("Pornfilmfestival: The Dating Game"), hour, dating) shouldBe true
    ListingShape.festivalsOlderNamesake(billed("Pornfilmfestival: The Dating Game"), dating, hour) shouldBe false
    // an undated namesake is no newer film; a stated year, or a banner naming no film festival, decides by the facts
    ListingShape.festivalsOlderNamesake(billed("Pornfilmfestival: The Dating Game"), hour, dating.copy(year = None)) shouldBe false
    ListingShape.festivalsOlderNamesake(billed("Pornfilmfestival: The Dating Game", year = Some(2024)), hour, dating) shouldBe false
    ListingShape.festivalsOlderNamesake(billed("Kino Seniora: The Dating Game"), hour, dating) shouldBe false
  }

  "a piece billed beside the film" should "be a subtitle, performer or show of its own words, never the venue's wording around a film" in {
    def film(title: String, original: Option[String] = None, directors: Seq[String] = Nil) =
      Film(title, original, directors = Some(directors))
    def beside(raw: String, films: Film*) = ListingShape.billedBeside(listing(KinoMuza, raw), films)
    // the identity-unmatched capture's agreed wrong takes (2026-10-13): a documentary's subtitle, a dance show, a comedian,
    // a programme's piece before the film, an event named like a film, a concert line-up
    beside("Femme - Frauen heilen die Welt", film("Femme")) shouldBe defined
    beside("Dave - Music in MotionTBA", film("Dave")) shouldBe defined
    // "Q&A"'s letters are no words of the venue's: a piece holding the article "a" is a subtitle like any other
    beside("Femme - A Journey Through Healing", film("Femme")) shouldBe defined
    beside("Athanor - Startblock", film("Athanor")) shouldBe defined
    // a dash spaced after its piece only breaks it too, as the title's searches split it: UK Regal Stowmarket's tribute
    // concert, filled as the 2025 film (recording 38713274617); a hyphen within a word breaks nothing
    beside("Song Sung Blue- The Music of Neil Diamond", film("Song Sung Blue")) shouldBe defined
    beside("Spider-Man", film("Spider")) shouldBe None
    beside("SKRZYŻOWANIE - 50 na 51 - spotkanie z Janem Englertem", film("Skrzyżowanie")) shouldBe None
    beside("Giorgia Fumo - OUT OF OFFICE", film("Out of Office")) shouldBe defined
    beside("FBF: Freud and Gale: Making It Up", film("Making It Up")) shouldBe defined
    beside("Kids Club: CBeebies Panto 2026: Treasure Island", film("Treasure Island")) shouldBe defined
    beside("The Tea Alchemist - World Premiere + Cast & Crew Q&A OmeU, keine Angabe", film("World Premiere")) shouldBe defined
    beside("Wohnzimmerkonzerte Festival - Toi Et Moi | Ronja Maltzahn | Finn Moriz | Flora Falls", film("Du und ich", Some("Toi et moi"))) shouldBe
      defined
    // a film titled only by a screening note's words is the note, whatever the other pieces' words: UK The Garden Cinema's
    // "Köln Tracks: … + Q&A" took the 1990 "Q & A" once "concert" became an event word (convergence 38606701583)
    beside("Köln Tracks: The Legend Of Keith Jarrett’s Köln Concert + Q&A", film("Q & A")) shouldBe defined
    beside("Nosferatu + Talk", film("Talk")) shouldBe defined
    // and a note alone is no billing beside anything
    beside("Q&A", film("Q & A")) shouldBe None
    // the venue's own wording: a banner in its slot, an event or edition, a programme, a note, the film's director or quotes
    beside("Somali Film Festival: Lifeline", film("Lifeline")) shouldBe None
    // a box office's certificate note is no piece of the billing (UK Lighthouse Poole's "Family Cinema: Paddington -
    // Cert PG", recording 38713274617), wherever else the venue bills it
    beside("Family Cinema: Paddington - Cert PG", film("Paddington")) shouldBe None
    beside("Digger (15) 129 mins", film("Digger")) shouldBe None
    // a strand's banner a colon closes, a screening programme among its pieces, all of it — DE Filmrauschpalast's numbered
    // Hong Kong strand before Fruit Chan's film (capture 2026-10-13)
    beside("SPECIAL: 2. Dangerous Encounters – Hong Kong im Filmrausch: MADE IN HONG KONG", film("Made in Hong Kong", Some("Xiang Gang Zhi Zao"))) shouldBe
      None
    beside("IT FOLLOWS - HALLOWEEN SPECIAL", film("It Follows")) shouldBe None
    beside("Fatherland - Film Club", film("Fatherland")) shouldBe None
    beside("DKF Szpula – DRUGIE ŻYCIE", film("Drugie życie")) shouldBe None
    // DE rights the model's own takes lost (2026-10-14): a talk before the film, the director in the house, a festival's
    // week, a word of the film's own title the venue misspelt
    beside("Live - Vortrag: Portugal - Der Wanderfilm", film("Portugal - Der Wanderfilm")) shouldBe None
    beside("BANKOMATT – Schweizer Filmwoche – mit Regisseur!", film("Bankomatt")) shouldBe None
    beside("SPECIAL: Jazzfest Community Week: SOUNDTRACK TO A COUP D’ETAT", film("Soundtrack to a Coup d'Etat")) shouldBe None
    beside("Living - Einma wirklich leben", film("Living - Einmal wirklich leben", Some("Living"))) shouldBe None
    beside("Living - Ein Abend mit Ulla Meinecke", film("Living - Einmal wirklich leben", Some("Living"))) shouldBe defined
    // PL: what a screening adds after the film ("+"), a programme's tags piped after it, a silent film under a programme
    beside("OPĘTANIE + TRASA PLAKATOWA", film("Opętanie")) shouldBe None
    beside("Królestwo Kensuke | EKO-KINO | ZIELONE INSTYTUCJE KULTURY", film("Królestwo Kensuke")) shouldBe None
    beside("Spieleabend | Command Tower", film("Spieleabend")) shouldBe defined
    beside("Film+Musikfest: Greta Garbo: The Temptress", film("The Temptress").copy(year = Some(1926))) shouldBe None
    beside("Film+Musikfest: Arthur Robison: THE INFORMER", film("The Informer").copy(year = Some(2019))) shouldBe defined
    beside("MUSICAL MITTWOCH - Das Phantom der Oper", film("Das Phantom der Oper").copy(year = Some(1925))) shouldBe defined
    // DE: the billing opening with the film's own two-piece title, a birthday glued to it; one of the film's own titles
    // piece for piece, one piece re-worded
    beside("LA BOUM - Die FeteZum 60. Geb. von Sophie Marceau!", film("La Boum - Die Fete", Some("La Boum"))) shouldBe None
    // the same venue's birthday note beside a documentary named after its subject: not the 2012 drama (labelled wrong)
    beside("HANNAH ARENDT - Denken ist gefährlichZum 120. Geb. von Hannah Arendt", film("Hannah Arendt")) shouldBe defined
    val vermeer = film("Vermeer: Die Jahrhundertausstellung").copy(alternativeTitles = Seq("Exhibition on Screen: Vermeer - The Greatest Exhibition"))
    beside("Exhibition on Screen: Vermeer - Die Blockbuster-Ausstellung", vermeer) shouldBe None
    beside("On the Road - En el Camino", film("On the Road - Unterwegs", Some("On the Road"))) shouldBe defined
    // the film's own tagline, its subtitle (DE "Frauen bildet Banden - Eine Spurensuche zur Geschichte der Roten Zora")
    val banden = film("Frauen bildet Banden")
    thePoint {
      beside("Frauen bildet Banden - Eine Spurensuche zur Geschichte der Roten Zora", banden) shouldBe defined
      beside("Frauen bildet Banden - Eine Spurensuche zur Geschichte der Roten Zora",
        banden.copy(taglineKey = Film.taglineKeyOf("Eine Spurensuche zur Geschichte der Roten Zora"))) shouldBe None
      BillingParse("LÍDA BAAROVÁ – DOOMED BEAUTY").dashedPair shouldBe true
      BillingParse("DONNERSTAGSKNEIPE + X").dashedPair shouldBe false
      BillingParse("Dio - Alive - eine Hommage an Ronnie James Dio").dashedPair shouldBe false
      // three works or more listed by name, a comma between each: a programme (DE "Retro - An Undiscovered World, …")
      BillingParse("Retro - An Undiscovered World, Running High, Carrying Dreams: The Weight Between").listsWorks shouldBe true
      BillingParse("Paris, Texas - 40th Anniversary").listsWorks shouldBe false
      BillingParse("Ich, du, wir alle - Ein Film über uns").listsWorks shouldBe false
      beside("Dolina Issy | Poniedziałki z Konwickim: pisarz – scenarzysta – reżyser", film("Dolina Issy", directors = Seq("Tadeusz Konwicki"))) shouldBe
        None
      beside("KÖNIG DROSSELBART - EIN ADVENTSMÄRCHEN FÜR KINDER", film("König Drosselbart")) shouldBe None
      beside("Geliefert (ver.di)", film("Geliefert")) shouldBe None
      beside("Digger (15) 129 mins", film("Digger")) shouldBe None
      beside("DAS LEHRERZIMMER - ABO 9", film("Das Lehrerzimmer")) shouldBe None
      beside("Judas and the Black Messiah + Panel Discussion", film("Judas and the Black Messiah")) shouldBe None
      beside("Wicker (15) 105 mins *MATINEE*", film("Wicker")) shouldBe None
      beside("Zaproszenie | Zobacz przedpremierowo", film("Zaproszenie")) shouldBe None
      beside("Hilfe, es weihnachtet sehr - DELUXE ABEND", film("Schöne Bescherung").copy(alternativeTitles = Seq("Hilfe, es Weihnachtet sehr"))) shouldBe
        None
      beside("Klątwa doliny węży – z autorską narracją Łony (pokaz jednorazowy)", film("Klątwa doliny węży")) shouldBe None
      beside("Olympia 1936 / 2026 - Leni Riefenstahl: OLYMPIA 1 - FEST DER VÖLKER", film("Olympia - Fest der Völker", directors = Seq("Leni Riefenstahl"))) shouldBe
        None
      beside("Festiwal Korelacje: „Zemsta” z autorską narracją Artura Andrusa", film("Zemsta")) shouldBe None
      beside("Dni Kina Niemego - 100 lat temu: SYMFONIA ZMYSŁÓW", film("Flesh and the Devil").copy(alternativeTitles = Seq("Symfonia zmysłów"))) shouldBe None
      // the listing's own original title beside its title, and a billing the film's title names no whole piece of
      ListingShape.billedBeside(listing(KinoMuza, "Hacer Mucho con Poco - Do More With Less").copy(originalTitle = Some("Do More With Less")),
        Seq(film("Hacer Mucho con Poco"))) shouldBe None
      beside("Johnny English Strikes Again", film("Johnny English")) shouldBe None
    }
  }

  "a title ending in a stage work's name" should "bill the work only beside a house, a relay or a season" in {
    def stages(title: String, original: Option[String] = None) =
      ListingShape.stagesAWork(listing(KinoMuza, title).copy(originalTitle = original))
    // prod 2026-11-11: films whose titles END in a stage work's name or alias ("Rocky" of "Rocky the Musical", "Nine",
    // "Mother", "The Hat" of "The Man Who Mistook His Wife for a Hat", the opera "1984"), read as its relay, their
    // posters kept out of the evidence
    Seq("I Play Rocky", "Jestem Rocky", "Senior Screening: I Play Rocky", "Wild Horse Nine", "Wild Horse Nine (15)",
      "The Cat in the Hat", "Dr. Seuss' The Cat in the Hat", "All About My Mother", "Dune (1984)", "Three Days of the Condor",
      "The Lord of the Rings: The Return of the King (Extended Edition)").foreach(title => withClue(title)(stages(title) shouldBe false))
    // a house's relay the work's name ends a piece of: the house's word run on, its initials, its season, its banner
    Seq("Opera-makbet - retransmisja", "Opera-manon", "MET Manon", "Royal Ballet & Opera- Tosca", "RB&O 26/27: Romeo & Juliet",
      "Met Opera 2026/27: Camille Saint-Saëns SAMSON ET DALILA", "Royal Ballet and Opera Sezon Kinowy 2026-27: Cosi fan tutte. Tak czynią wszystkie",
      "EVENTOS 26-27  EL CASCANUECES", "The Royal Opera: Carmen [Revival]", "La Bayadère (Opéra de Paris)",
      "Rocky the Musical", "Andrew Lloyd Webber's Starlight Express (PG)").foreach(title => withClue(title)(stages(title) shouldBe true))
    // a piece of a title naming its season, as the season production's searches read it (DE Cineplex Lörrach's "MET Opera
    // 2024/25: Jacques Offenbach LES CONTES D´HOFFMANN"): its composer before the work
    StageRelays.stageWorksBilledInSeason(Seq("Jacques Offenbach LES CONTES D´HOFFMANN")) should not be empty
  }

  "a relay" should "be told by its stage work, its house or season, or a concert film's venue" in {
    ListingShape.stagesAWork(listing(KinoMuza, "OPERA-COSI FAN TUTTE")) shouldBe true
    // ES mk2's ballet relay, billed bare: Adam's ballet, which Wikidata files under "ballet" (Q15079786), a class the
    // generated table never asks for — not Allégret's unfinished 1939 film the families agreed on (taquilla's "(Cine)" tag
    // the normaliser strips)
    ListingShape.stagesAWork(listing(KinoMuza, "Le Corsaire (Cine)").copy(cleanTitle = "Le Corsaire")) shouldBe true
    ListingShape.billsAHouse(listing(KinoMuza, "OPERA-MAKBET - retransmisja")) shouldBe true
    ListingShape.billsAHouse(listing(KinoMuza, "Klondike")) shouldBe false
    // "roh" was a bare house word here: Okiura's anime billed a house; a house's initials read as the stage relay reads them
    ListingShape.billsAHouse(listing(KinoMuza, "Jin-Roh - Die Wolfsbrigade")) shouldBe false
    ListingShape.billsAHouse(listing(KinoMuza, "Tosca (ROH)")) shouldBe true
    ListingShape.billsAHouse(listing(KinoMuza, "Carmen (RB+O 2026/27)")) shouldBe true
    // one reading of a silent billing against a sound-era film, for the model's node and the agreement's listing
    ListingShape.silentBillingDenies(Some(2024)) shouldBe true
    ListingShape.silentBillingDenies(Some(ListingShape.SilentEraEnd)) shouldBe false
    ListingShape.silentBillingDenies(None) shouldBe false
    // a span of years far from its screenings is the title's text, no season: DE "Warschau 1944/45" read as a relay
    val october = ScreeningDays.of(Seq(java.time.LocalDate.of(2026, 10, 20)))
    val warsaw  = listing(KinoMuza, "Warschau 1944/45").copy(screenings = october)
    ListingShape.billsAHouse(warsaw) shouldBe false
    Evidence.of(warsaw, None).measured.seasonYear shouldBe None
    Evidence.of(listing(KinoMuza, "Royal Ballet 2026/27: Carmen").copy(screenings = october), None).measured.seasonYear shouldBe Some(2026)
    val concert = listing(KinoMuza, "Hauser symfonicznie z Royal Albert Hall")
    ListingShape.relays(concert, concert.rawTitle.toLowerCase(java.util.Locale.ROOT)) shouldBe true
    val film = listing(KinoMuza, "Klondike")
    thePoint {
      ListingShape.relays(film, film.rawTitle.toLowerCase(java.util.Locale.ROOT)) shouldBe false
    }
  }

  "a raw title alone" should "relay a screened broadcast, and a film's title not" in {
    ListingShape.relaysTitle("NT Live: Hamlet") shouldBe true
    ListingShape.relaysTitle("Lalka") shouldBe false
  }
}

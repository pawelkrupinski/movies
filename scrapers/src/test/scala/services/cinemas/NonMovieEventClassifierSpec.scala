package services.cinemas

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.titles.NonMovieEventClassifier

/** Ground truth is the live prod corpus: every title below was actually scraped
 *  into `movies`. The two lists are the line the product owner drew — "filter
 *  stray live events, keep cinema broadcasts and art documentaries". */
class NonMovieEventClassifierSpec extends AnyFlatSpec with Matchers {

  // Stray live stage/music events that leaked in from small venues' own
  // ticketing — concerts, stand-up, kabaret, recitals, theatre plays.
  private val liveEvents = List(
    "Edyta Geppert - recital",
    "Pani domu jest tylko jedna - spektakl komediowy",
    "SIOSTRZYCZKI - koncert komediowy",
    "\"Seks dla Opornych\"/ Teatr Skene Warszawa",
    "Katarzyna Piasecka - Nowy program stand-up „BAGUS”",
    "Kabaret Chyba - Rodzina to jest siła!",
    "Piotr Bałtroczyk Stand-up",
    "Rafał Rutkowski stand-up: Wehikuł czasu",
    "Tenorzy przy świecach - koncert, który porusza serce",
    "Gwiazdorska gala wiedeńska – \"wszystkie drogi prowadzą do wiednia\"",
    "Gala Baletowa - Viola Dance",
    "Ognisty ptak i lisica Ryśka - Teatralne popołudnie dla dzieci i rodziców",
    "Kabaret młodych panów − z żartami nie ma żartów",
    "Magiczny koncert – bajki świata",
    "Kabaret K2 - Jedziemy na luzie",
    "Mariusz kałamaga stand up",
    "Relaksacyjny koncert kamertonowy",
    "Wiedeńska noc: gala noworoczna z grand étoile orchestra",
    "Światowa gala muzyczna",
    "Koncert magdaleny kumorek i macieja tubisa",
    "Koncert „nie dokazuj! największe przeboje marka grechuty i jana kantego pawluśkiewicza”",
    "Poranek teatralny dla najnajów \"prościutko\"",
    "Koncert Taneczny",
    "10 głosów, jedna scena - koncert 10 tenorów",
    "Anna lipiak i grzegorz niemczuk - solo i w duecie - recital fortepianowy",
    "Diamentowy koncert. 60-lecie - koncert zespołu czerwone gitary",
    "Kochane pieniążki - spektakl komediowy z teatru capitol w warszawie",
    "Miłość i polityka - spektakl komediowy",
    "Orkiestra księżniczek - koncert wiedeński",
    "Rubinowe gody - spektakl komediowy",
    "Wesoła wdówka - operetka franza lehára w wykonaniu teatru muzycznego arte creatura",
    "Wieczorek pożegnalny - spektakl komediowy",
    "Koncert Joscho Stephan Trio",
    "\"Przeboje wiedeńskiej operetki cz.2\" - koncert Sala Widowiskowa w Solcu-Zdroju",
    "Stand-up  Mama na Obrotach",
    "Sobota z teatrem dla dzieci - czerwony kapturek",
    "Okładka „Noc Kupały”  koncert zespołu Wowakin i Niny Kodorskiej",
    "Kabaret Trzecia Strona Medalu - \"Kryzys złotego wieku\"",
    "Koncert studium wokalnego",
    "Spektakl- Pomoc Domowa",
    "Koncert muzyki disneya",
    "Dorota piotrowska & sound circle - voices of human consciousness - zaduszkowy koncert jazzowy",
    "GALA ROZDANIA NAGRÓD - 19. MFFA ANIMATOR",
    "KONCERT ZTL SANOK",
    "Koncertztlsanok",                                  // collapsed spelling, same event
    "Gala uczniów szkoły muzycznej yamaha",
    "Koncert i dyskusja Yannis Patoukas i Mathijs Leeuwis",
    "SPEKTAKL - Moja wersja prawdy",
    "Spektakl - Królowe życia",
    "Spektakl „mglisty skarb tutanchamona”",
    "Spektakl_kubuś fatalista i jego pan",              // underscore separator, still a spektakl
    "Kabaret Paranienormalni",
    // Music recitals/tributes that don't say "koncert" outright.
    "Back to the 90's symfonicznie",
    "Bochnia rocks - jazz sabbath",
    "Back to amy show - pamięci amy winehouse",
    "Nosferatu - symfonia grozy - halloween z horrorem i muzyką na żywo zespołu czerwie w ramach projektu dom otwarty",
    // Silesian folk/variety shows — caught via "szlagier"/"biesiada".
    "Szlagierowa uczta z radiem silesia",
    "Szlagierowy zawrót głowy",
    "Śląsko-góralska biesiada z tvs",
    // Gift vouchers, incl. the space-collapsed spelling.
    "Bonpodarunkowy",
    // Blind / mystery screenings, incl. the space-collapsed spelling.
    "Seans w ciemno_7.26",
    "Sneak Preview",       // kinoprogramm.com's spelling of the same mystery screening
    "OV Sneak-Preview",
    "CineSneak",
    "Ukrytyseanswciemno",
    // Standalone festival panels / author meetings — no film attached.
    "Ravekjavikxnckfbestiawdzunglipaneldyskusyjny",
    "Opowieści z wojennej ukrainy – spotkanie z tetianą kolesnychenko",
    "Mundiale polskich spraw – spotkanie ze stefanem szczepłkiem",   // "ze", not "z"
    "W świecie polikryzysu. Jak chronić wspólnotę, klimat i fakty? – debata z udziałem gości festiwalu"
  )

  // Kept on purpose: "event cinema" broadcasts (opera/ballet/theatre/concert
  // transmissions and concert films) and art DOCUMENTARIES — all real cinema
  // content that merely contains event vocabulary.
  private val cinemaContent = List(
    "Sneakers - Die Lautlosen",   // a real film, as is the 2025 animation "Sneaks"
    "Sneaks",
    // Broadcasts — carry a broadcast marker that vetoes the event verdict.
    "Royal Ballet and Opera Sezon Kinowy 2026-27: Carmen",
    "Royal Ballet and Opera Sezon Kinowy 2026-27: Manon",
    "Royal Ballet and Opera Sezon Kinowy 2026-27: Dziadek do orzechów",
    "André Rieu. Niech żyje Maastricht! Retransmisja letniego koncertu z Maastricht",
    "ANDRÉ RIEU W KINIE „Niech żyje Maastricht!” najnowszy letni koncert Króla Walca!",
    "90 URODZINY PAVAROTTIEGO | retransmisja koncertu",
    "„90. urodziny Pavarottiego” Koncert gwiazd z Arena di Verona 2025",
    "90. rocznica urodzin Pavarottiego- Koncert gwiazd z Arena di Verona Napisy PL",
    "SZTUKA NA EKRANIE - KONCERT 90 URODZINY PAVAROTTIEGO",
    "Niebezpieczne związki | TEATR W KINIE | National Theatre Live",
    "Wszyscy moi synowie | TEATR W KINIE | National Theatre Live",
    "Playboy zachodniego świata | TEATR W KINIE | National Theatre Live",
    "Audiencja | TEATR W KINIE | National Theatre Live",
    "Warszawa Konwickiego. Pokaz filmu „Jak daleko stąd, jak blisko” i koncert",
    // Art documentaries — never trip a marker (art words aren't markers; the
    // venue's "Kinoteatrze" survives the \bteatr word boundary).
    "TURNER & CONSTABLE. PRZEŁOMOWA WYSTAWA 2D NAP.",
    "SZTUKA W CENTRUM. NOWOŚCI 2026 | Turner & Constable. Przełomowa wystawa",
    "Wielka Sztuka w Kinoteatrze Rialto - David Hockney. Pejzaże, portrety",
    "Wielka Sztuka w Kinoteatrze Rialto - Hopper. Amerykańska love story",
    "Wielka Sztuka w Kinoteatrze Rialto - Canaletto i sztuka Wenecji",
    "Wielka Sztuka w Kinoteatrze Rialto - Velázquez i jego tajemnica",
    "Wielka Sztuka w Kinoteatrze Rialto - Świt impresjonizmu: Paryż 1874",
    // Real films whose title merely contains event vocabulary.
    "Społeczeństwo spektaklu",
    // A film screened under an award-gala banner ("Banner | Film") — the
    // documentary "Pieśni lasu". The pipe keeps it; a bare "gala …" is dropped.
    "Gala Wręczenia Nagrody Wolności | Pieśni lasu",
    // Real films + a bolted-on talk/Q&A: the film makes them cinema content. A
    // "+", a "|" banner, or a screening word (pokaz/seans/przedpremiera) vetoes
    // the discussion verdict — so prelekcja/spotkanie/Q&A here are KEPT.
    "Salto - pokaz + prelekcja",
    "Konwicki. Salto + prelekcja",
    "Frankenstein (2025) + Frankenstein (1910) + prelekcja",
    "Śmiech przez łzy: Chłopaki nie płaczą + prelekcja",
    "WAJDA: re-wizje: Brzezina (1970): pokaz z prelekcją wideo Joanny Najbor",
    "The Room + spotkanie z Gregiem Sestero | Najlepsze z Najgorszych",
    "Big Shark-Seans specjalny + Q&A z Gregiem Sestero | Najlepsze Z Najgorszych",
    "Kino letnie 2026: Przekleństwa niewinności (1999) - Pokaz Przedpremierowy + prelekcja Sebastiana Smolińskiego",
    // Real films whose title collides with a new folk/music marker word — these
    // must survive (no bare `uczta`/`zawrót głowy`/`symfonia` markers).
    "Uczta Babette",
    "Zawrót głowy",                     // PL title of Hitchcock's "Vertigo"
    "Nosferatu - symfonia grozy"        // the 1922 film itself, no "na żywo" decoration
  )

  "isLiveEvent" should "flag every stray live stage/music event" in {
    liveEvents.foreach { t =>
      withClue(s"expected live-event: [$t] ") { NonMovieEventClassifier.isLiveEvent(t) shouldBe true }
    }
  }

  it should "keep broadcasts, art documentaries and films that merely contain event words" in {
    cinemaContent.foreach { t =>
      withClue(s"expected KEPT: [$t] ") { NonMovieEventClassifier.isLiveEvent(t) shouldBe false }
    }
  }

  it should "not flag ordinary film titles" in {
    List(
      "Dune: Part Two", "Diabeł ubiera się u Prady 2", "Avatar",
      "Społeczeństwo spektaklu",          // "spektaklu" inflected — a real film
      "Super Mario Galaxy Film",          // "Galaxy" ≠ \bgala\b
      "Żółtodzioby Galaktyki"             // "Galaktyki" ≠ \bgala\b
    ).foreach(t => withClue(s"[$t] ") { NonMovieEventClassifier.isLiveEvent(t) shouldBe false })
  }

  // A yoga class and a silent disco arrive through the same ticketing surface as
  // the films, and neither is a film ANYWHERE — so these two stay national.
  // Real titles, read off the Zamek Szczecin portal on 2026-08-05.
  it should "drop activity classes and silent-disco nights" in {
    val notFilms = Seq(
      "JOGA W CHMURACH – STUDIO JOGI BARDZO BOSKIE - LATO NA TARASACH 2026",
      "ZAMKOWE SILENT DISCO - LATO NA TARASACH 2026")
    notFilms.foreach(t => withClue(s"$t\n")(NonMovieEventClassifier.isLiveEvent(t) shouldBe true))
  }

  // The instrumental/accusative "jogą"/"jogę" end on a Polish letter, which Java's
  // ASCII-only `\b` never counts as a word character — so a trailing `\b` after
  // them can never match and the marker only ever caught "joga"/"jogi".
  it should "drop a workshop sold with no film, and keep a screening a workshop comes with" in {
    // Kino w Ratuszu (Zduńska Wola, MSI): pottery workshops through the film ticketing, which the resolver then
    // matched to the film "Grudzień" (2025) by the month in its title.
    Seq("Warsztaty ceramiczne listopad/ grudzień 2026", "Warsztaty rękodzieła dla dorosłych", "WARSZTATY CERAMICZNE")
      .foreach(t => withClue(s"$t\n")(NonMovieEventClassifier.isLiveEvent(t) shouldBe true))
    // a workshop beside the screening it comes with, or a film workshop's own films, stays
    Seq("Akademia Pana Kleksa - warsztaty i film", "Rodzina w kinie: Filmy non-camerowe + warsztaty filmowe",
      "Kino Frajda | Warsztaty Pachnące eksperymenty Rodzinna sobota w SDK", "Warsztat (2026)")
      .foreach(t => withClue(s"$t\n")(NonMovieEventClassifier.isLiveEvent(t) shouldBe false))
  }

  it should "drop a yoga class spelled with an inflection ending in a Polish letter" in {
    Seq("Poranek z jogą na tarasie", "Zapraszamy na jogę", "RELAKS Z JOGĄ")
      .foreach(t => withClue(s"$t\n")(NonMovieEventClassifier.isLiveEvent(t) shouldBe true))
  }

  // A venue's own programme name is NOT a national rule: on its own the shared
  // classifier must not know what "Lato na tarasach" is. The client that owns the
  // venue supplies it (see KinoZamekClientSpec).
  it should "leave one venue's series name to that venue's client" in {
    val terraceSeason = Seq("SWING LOVERS- LATO NA TARASACH 2026", "BUENA VISŁA – LATO NA TARASACH 2026")
    terraceSeason.foreach(t => NonMovieEventClassifier.isLiveEvent(t) shouldBe false)

    val marker = Seq("""lato\s+na\s+tarasach""".r)
    terraceSeason.foreach(t => withClue(s"$t\n")(NonMovieEventClassifier.isLiveEvent(t, marker) shouldBe true))
  }

  // ACME Screening Room (Lambertville, NJ) bills its talks in English, after the film:
  // "post-screening Q&A", "Plus Q&A" — the English counterparts of "pokaz" and "+".
  it should "keep a film billed with an English post-screening Q&A, and still drop a bare one" in {
    Seq(
      "Spotlight on Cinema: “The Peasants” with Introduction by Dylan Mayer AND post-screening Q&A with writers/directors DK Welchman and Hugh Welchman",
      "Pollock Plus Q&A with Carol Cruickshanks",
      "My 9/11: Reflecting on the 25th Anniversary Plus Q&A with filmmaker"
    ).foreach(t => withClue(s"$t\n")(NonMovieEventClassifier.isLiveEvent(t) shouldBe false))
    NonMovieEventClassifier.isLiveEvent("Q&A with Carol Cruickshanks") shouldBe true
  }

  it should "keep the films those events sit beside on the same page" in {
    val films = Seq(
      "CZERWONY KAPTUREK", "KRONIKA WYPADKÓW MIŁOSNYCH", "OPOWIEŚĆ O ZŁOTEJ RYBCE",
      "CZŁOWIEK Z MARMURU – WAJDA: re- wizje", "VIRIDIANA – BUÑUEL. NIECH ŻYJĄ KAJDANY",
      // `disco` alone would have taken this one down with the silent-disco night.
      "Disco Polo")
    films.foreach(t => withClue(s"$t\n")(NonMovieEventClassifier.isLiveEvent(t) shouldBe false))
  }

  // Event-cinema BROADCASTS are films for our purposes — the opera/ballet season
  // is exactly the high-value stock the scrape horizon exists to reach. Real
  // Kino Kijów titles from its 2026-10 and 2026-08 pages.
  it should "keep opera-season broadcasts, which are screenings not stage shows" in {
    val broadcasts = Seq(
      "OPERA 2026/2027 - COSI FAN TUTTE",
      "OPERA 2026/2027 - MAKBET",
      "OPERA 2026/2027 - SAMSON I DALILA- RETRANSMISJA",
      "OPERA - Wesoła wdówka - RETRANSMISJA")
    broadcasts.foreach(t => withClue(s"$t\n")(NonMovieEventClassifier.isLiveEvent(t) shouldBe false))
  }

  // Końskie's culture centre sells its magic shows through the same biletyna
  // page as its film screenings ("Iluzjonista Adrian Mitoraj", 2026-11-14). The
  // films these words also name must survive: "Iluzjonista" (2006), "Iluzja",
  // "Drzewo magii" (The Magic Faraway Tree), Warsaw's Kino Iluzjon.
  it should "drop an illusionist's or magician's show, but not a film named for one" in {
    Seq(
      "Iluzjonista Adrian Mitoraj",
      "ILUZJONISTA MAREK KRZYŻANOWSKI",
      "Pokaz magii dla dzieci",
      "Magik Tomasz Kowalski - show",
      "Iluzjonista Jan Nowak - pokaz iluzji",
      "Wieczór iluzji z Mistrzem",
    ).foreach(t => withClue(s"expected live-event: [$t] ")(NonMovieEventClassifier.isLiveEvent(t) shouldBe true))
    Seq(
      "Iluzjonista", "Iluzjonista (2006)", "Iluzja", "Iluzja 2", "Iluzja 3",
      "Drzewo magii", "Drzewo magii - dubbing", "Drzewo magii - seanse z konkursami",
      "Magik", "Kino Iluzjon zaprasza: Vertigo", "Iluzjonista - pokaz filmu",
    ).foreach(t => withClue(s"expected KEPT: [$t] ")(NonMovieEventClassifier.isLiveEvent(t) shouldBe false))
  }

  // A title alone can't tell Fosse's "Kabaret" (1972) or Mihăileanu's "Koncert"
  // (2009) from a cabaret night or a gig: the event vocabulary IS the film's
  // name. What tells them apart is what the listing states — a director credit
  // AND a production year is a film's record. Either alone is not: a theatre
  // play credits its director, an event row can carry a catalogue year.
  private def listing(title: String, director: Seq[String] = Nil, year: Option[Int] = None) =
    models.CinemaMovie(models.Movie(title, releaseYear = year), models.KinoMuza, None, None, None, Nil, director, Nil)

  "isLiveEvent on a listing" should "keep a film whose title is event vocabulary when it carries a film's credits" in {
    Seq(
      listing("Kabaret", Seq("Bob Fosse"), Some(1972)),
      listing("Koncert", Seq("Radu Mihăileanu"), Some(2009)),
      listing("Koncert życzeń", Seq("Jerzy Passendorfer"), Some(1967))
    ).foreach(l => withClue(l.movie.title)(NonMovieEventClassifier.isLiveEvent(l) shouldBe false))
  }

  it should "still drop the event rows that carry only part of a film's record" in {
    NonMovieEventClassifier.isLiveEvent(listing("Kabaret K2 - Jedziemy na luzie")) shouldBe true
    NonMovieEventClassifier.isLiveEvent(listing("Pani domu jest tylko jedna - spektakl komediowy", Seq("Jan Kowalski"))) shouldBe true
    NonMovieEventClassifier.isLiveEvent(listing("SIOSTRZYCZKI - koncert komediowy", year = Some(2026))) shouldBe true
  }

  "isMysteryScreening" should "name a sneak preview anywhere, and nothing a German title merely shares a word with" in {
    Seq("Sneak Preview", "OV Sneak-Preview", "CineSneak", "Seans w ciemno").foreach(
      NonMovieEventClassifier.isMysteryScreening(_) shouldBe true)
    Seq("Die Tribute von Panem - The Hunger Games", "Sneakers - Die Lautlosen", "Sneaks").foreach(
      NonMovieEventClassifier.isMysteryScreening(_) shouldBe false)
  }

  it should "name a sneak billed with no film, and keep one that names its film" in {
    // German venues, prod 2026-10-12: 48 cards were titled just "Sneak".
    Seq("Sneak", "Kult-Sneak", "Horror Sneak FSK 18", "OV-Sneak", "Sneak 1343", "Horror Classics Sneak Vol. 83",
      "Cult Sneak of Horror", "Kult Sneak FSK 16", "Retro Sneak", "Klassiker Sneak",
      // …one word with its strand ("Kultsneak", Cineplex, DE recording of 2026-10-14), or dated by its month
      // ("Sneak_nov", Filmwerk Gütersloh) as by its week below.
      "Kultsneak", "Originals Kultsneak", "Sneak_nov", "Sneak Dezember", "Sneak Oktober 2026").foreach(t =>
      withClue(t)(NonMovieEventClassifier.isMysteryScreening(t) shouldBe true))
    Seq("Hope Sneak", "Classic Sneak – Couples", "Sneaky Pete", "Sneak Over", "Sneaky Frights", "Novocaine Sneak").foreach(t =>
      withClue(t)(NonMovieEventClassifier.isMysteryScreening(t) shouldBe false))
  }

  it should "name a sneak billed by its week or as an undisclosed original" in {
    // The DE recording of 2026-10-12 (Filmstarts venues): a sneak dated by calendar week, or billed as the
    // "original" / "mystery movie" / "surprise preview" it is.
    Seq("Sneak KW 43 26", "DIE KULT SNEAK KW 44 26", "The Original Sneak", "Original Sneak - Mystery Movie",
      "OV Sneak: The surprise preview").foreach(t =>
      withClue(t)(NonMovieEventClassifier.isMysteryScreening(t) shouldBe true))
  }

  it should "name a sneak billed by its genre, its brand or its occasion" in {
    // The DE recording of 2026-10-12 (run 38251516862): Casablanca-Programmkino, Filmpalast am ZKM, Zeise Kinos,
    // Metropolis Kino — none names a film.
    Seq("Grusel Sneak", "Cine Sneak", "SNEAK Extreme", "KLASSIKER SNEAK REVIEW - Special - Live").foreach(t =>
      withClue(t)(NonMovieEventClassifier.isMysteryScreening(t) shouldBe true))
    Seq("Classic Sneak – Melodrama", "Arsenal Sneak Tübinger Kinos", "Live Free or Die Hard").foreach(t =>
      withClue(t)(NonMovieEventClassifier.isMysteryScreening(t) shouldBe false))
  }

  it should "name a sneak billed by its night or its arthouse strand" in {
    // The DE recording of 2026-10-13 (run 38326582997): Cineplex Spandau and Titania, Atelier am Bollwerk, Cinema &
    // Kurbelkiste Münster — none names a film.
    Seq("Friday Night Sneak", "Arthaus Sneak Vol. 43", "Arthouse Sneak", "Montags-Sneak", "Late Night Sneak").foreach(t =>
      withClue(t)(NonMovieEventClassifier.isNonScreening(t) shouldBe true))
    // A night or strand word counts only beside "sneak": every word of the title must be a sneak's own.
    Seq("Hope Sneak", "Friday Night Lights", "Late Night with the Devil", "Saturday Night Fever", "Arthouse",
      "Night of the Living Dead", "Sunday Bloody Sunday", "Friday Night Dinner").foreach(t =>
      withClue(t)(NonMovieEventClassifier.isNonScreening(t) shouldBe false))
  }

  it should "name a sneak evening billed with its venue's own strand" in {
    // Endstation Kino's feed, DE recording of the pinned run 573: dotted words, "Abend" for the evening, no film.
    // Filmrauschpalast's "Filmrausch-Sneak" (DE recording of run 47718159681): the venue's own name, no film.
    Seq("endstation.horror.sneak.abend", "endstation.sneak.abend", "Sneak Abend", "Filmrausch-Sneak").foreach(t =>
      withClue(t)(NonMovieEventClassifier.isNonScreening(t) shouldBe true))
    Seq("Endstation Sehnsucht", "Der Abend", "Hope Sneak Abend", "Filmrausch").foreach(t =>
      withClue(t)(NonMovieEventClassifier.isNonScreening(t) shouldBe false))
  }

  // The listings box-office staff create to try their own site: BFI Southbank's "Z Test Show
  // please ignore" (cinemas.bfi.org.uk, 2026-10-12), Spektrix's "Website Test Event 2".
  "isLiveEvent and isNonScreening" should "drop a box office's own test listing, in any feed" in {
    Seq("Z Test Show please ignore", "Website Test Event 2", "TEST SCREENING - do not book").foreach { t =>
      withClue(t)(NonMovieEventClassifier.isLiveEvent(t) shouldBe true)
      withClue(t)(NonMovieEventClassifier.isNonScreening(t) shouldBe true)
    }
    Seq("The Test", "Test Pilot", "Screen Test", "Ignore All Previous Instructions", "Beta Test").foreach(t =>
      withClue(t)(NonMovieEventClassifier.isLiveEvent(t) shouldBe false))
  }

  // Ground truth: the German feeds' corpus (Cineamo / kinoheld / Filmstarts), prod 2026-10-12.
  "isNonScreening" should "drop the readings, gigs, comedy nights and passes a German venue sells beside its films" in {
    Seq(
      "Konzert der JazzKur BigBand, Bad Wörishofen", "KONZERT: Acoustic Rock Night", "Konzert verbotene musik - verbotene musiker",
      "Konzertlesung „Sehnsuchtslied“", "Improtheater: Sie werden lachen, es geht um den Tod", "Sneak Impro - Theatersport geht ins Kino",
      "Stand-Up Comedy Night", "Punchline Comedy Show", "Comedy LIVE!: Stefan Danziger - Neues Programm (VORPREMIERE)",
      "Karaoke LIVE", "Gottesdienst", "Tischkickerturnier", "DF Tagesticket 3.11.26", "Montags ruhetag", "Montag Ruhetag",
      "Eine unmöglich schöne Reise - Lesung zur Alpenüberquerung", "Gude, Ihr Labbe! - Lesung mit Peter Kunz", "Lesung henni nachtsheim",
      "VORTRAG Frank Retzlaff", "PubUp-Kino-Quiz", "Ostberlin Poetry Slam Herbst", "OMV Poetry Slam", "Sneak",
      "Schöne Aussicht - Die Slam Poetry & Songwriting Show - mit The Lake and the Wolf und Andreas Weber"
    ).foreach(t => withClue(t)(NonMovieEventClassifier.isNonScreening(t) shouldBe true))
  }

  it should "drop a stage act a German venue bills by its performer, programme, band or show" in {
    // The DE recording of 2026-10-12 (Cineamo / kinoheld / Filmstarts): acts with no film record, unmatched.
    Seq(
      "Philipp Weber mit seinem neuen Programm „ABMARSCH! Zum Gipfel der Frechheit“", "WELTHITS AUF HESSISCH - NEUES PROGRAMM",
      "SATIRISCHER JAHRESRÜCKBLICK von SEVERIN GROEBNER", "LIVE: SBB – SMALL BIG BAND", "Moritz Hohl: Musst du wissen – Tour 2027",
      "QUOTIME - STATUS QUO TRIBUTE BAND", "ELVIS - TRIBUTE ABEND", "Hamburg Blues Band feat. Will Wilde",
      "Robbin Kapsalis & Grand Jam Houseband", "Hanne Kah Duo", "Ansa Sauermann Trio: Keine weiteren Fragen",
      "Benefizkonzert STERNSTUNDEN in der Heilig-Kreuz-Kirche", "fdsmusicdays: Konzert mit Anne Haigis",
      "Zugvogeltage: Konzert: Nordischer Zugfolk mit DreyBartLang", "Elegant im Porzellanladen - Musikkabarett Schwarze Grütze",
      "BRAIN LOADING – Die Comedy-Improshow", "Queer Me Up Comedyshow", "KASPERLTHEATER ZIRBELZUNDER: DER KUCHENDIEB",
      "Pipi Langstrumpf - Figurentheater Ingolstadt", "SCHNEEWITTCHEN - THEATERVERANSTALTUNG", "Zaubershow für Kinder - Zauberkunst hoch²",
      "Mindtrix - Zauberei & Mentalmagie", "Täuschungsmanöver Travestie Show", "Musikalische Abendandacht",
      "Buchlesung: Der Kardiologe - Protokoll eines Verbrechens", "Melanie Raabe liest aus: Daisy - und all deine Geheimnisse werden mir gehören",
      "ABENTEUER HIMALAYA - MULTIVISIONSVORTRAG", "Marokko (Live-Reportage)", "WORKSHOP: SOUND DESIGN", "QuizKino Live",
      // a reading stage by its name, the evening's title before it (DE recording of 2026-10-13: not the 1953 "Lili")
      "LILI - Lesebühne im Lichtspielhaus", "Sax Royal die Lesebühne",
      // a cabaret artist billed "with his programme", new or not (DE Kino im Waldhorn, prod 2026-12-13: Rether's live
      // "LIEBE" took the 2007 TV recording of it, tmdb 456935)
      "Hagen Rether mit seinem Programm: „LIEBE“", "Eva Karl Faltermeier mit ihrem Programm: „Ding Dong“",
      "Rolf Miller mit seinem Programm „Ich sag nix“"
    ).foreach(t => withClue(t)(NonMovieEventClassifier.isNonScreening(t) shouldBe true))
  }

  // DE Museum-Lichtspiele Tübingen bills its programme's fields joined by "|", the reading first (recording 3166): its
  // pipes join no film, and the author's book ("Broder") was asked of Wikidata as one. A film after a "+" still keeps it.
  it should "drop a reading billed first, its fields joined by pipes" in {
    Seq("Lesung und Gespräch | Dörte Hansen moderiert von Ingrid Abeln | Broder",
        "Lesung und Gespräch | Edgar Selge moderiert von Ingrid Abeln | Juras letzter Winter", "Buchlesung | Daisy")
      .foreach(t => withClue(t)(NonMovieEventClassifier.isNonScreening(t) shouldBe true))
    Seq("Broder | Lesung und Gespräch mit Dörte Hansen", "Lesung | Dörte Hansen + Der Vorleser")
      .foreach(t => withClue(t)(NonMovieEventClassifier.isNonScreening(t) shouldBe false))
  }

  it should "keep the films and relays those billings resemble" in {
    // Real films and broadcasts across the five recorded corpora of 2026-10-12, each carrying a film record.
    Seq(
      "Das weiße Band", "Und es war Sommer - Dieter Thomas Kuhn & Band", "Quartett", "Com Felipe Quartett", "Das Trio",
      "Berliner Philharmoniker LIVE: Das Silvesterkonzert 2026-27", "Berliner Philharmoniker LIVE: New Year’s Eve Concert 2025",
      "RB&O Live: Tosca (Oper)", "Ralph Turnheim live: Der Seeräuber (1926)", "Kurz Film Tour 2026 - Rolle 3",
      "BTS World Tour Arirang - Live Viewing", "Kinokonzert: Mut zum Leben", "Live - Vortrag: Portugal - Der Wanderfilm:",
      "WORKSHOP: FILMDREH", "Kino Workshop für Kinder + Film: Der wilde Roboter", "Die Tribute von Panem - Mockingjay: Teil 1"
    ).foreach(t => withClue(t)(NonMovieEventClassifier.isNonScreening(t) shouldBe false))
  }

  it should "keep films, concert films, broadcasts and a film with its talk bolted on" in {
    Seq(
      "Konzert-Special: Ozzy & Black Sabbath: Back To The Beginning", "Rammstein – Live in Mexico City", "Stummfilm-Konzert",
      "Die Tribute von Panem - The Hunger Games", "All that Jazz (OV)", "Saw (Horror-Filmnacht Special-Quiz um 21:30 Uhr)",
      "Zeise Shortfilm Slam", "Becoming Kim + Filmgespräch mit Regisseurin Susanne Kim",
      "Live - Vortrag: Südafrika - Der Kinofilm", "MET Opera Live im Kino: Macbeth", "Hope Sneak",
      "The Comedy of Terrors", "Slumdog Millionaire", "The First Slam Dunk"
    ).foreach(t => withClue(t)(NonMovieEventClassifier.isNonScreening(t) shouldBe false))
  }

  it should "keep a film whose own title is a quiz, a slam, a karaoke or a stand-up word" in {
    // "Quiz Show" (1994) is in the recorded DE corpus of 2026-10-12, and a sing-along "Vaiana: wersja karaoke" in the PL
    // one: the bare word is a film's as often as an event's, so only the event's own billing of it drops a listing.
    Seq(
      "Quiz Show", "Quiz Lady", "Slam", "Grand Slam", "Stand Up Guys", "Stand Up and Fight", "Karaoke",
      "Vaiana: wersja karaoke", "Vaiana - Karaoke-Version"
    ).foreach(t => withClue(t)(NonMovieEventClassifier.isNonScreening(t) shouldBe false))
  }

  it should "keep a film whose own title is a trio, a duo or a workshop, and drop the act or class billed as one" in {
    // A trio or duo is an act only as a performer's band ("Hanne Kah Duo"), a workshop a class only as the event bills
    // it ("WORKSHOP: SOUND DESIGN", "Schreibworkshop", "Workshops für Kinder") — the bare word is a film's own title.
    Seq("Trio", "Duo", "Trio (2024)", "The Workshop", "Workshop").foreach(t =>
      withClue(t)(NonMovieEventClassifier.isNonScreening(t) shouldBe false))
    Seq("Hanne Kah Duo", "Ansa Sauermann Trio: Keine weiteren Fragen", "WORKSHOP: SOUND DESIGN", "Schreibworkshop",
      "Workshops für Kinder", "Workshop mit Anna Maier").foreach(t =>
      withClue(t)(NonMovieEventClassifier.isNonScreening(t) shouldBe true))
  }

  it should "keep a Spanish title saying \"quizás\", which only begins like a quiz" in {
    Seq("Quizás, quizás, quizás", "Quizá mañana").foreach(t => withClue(t)(NonMovieEventClassifier.isNonScreening(t) shouldBe false))
  }

  "isBroadcastLabel" should "read a piece that is only a broadcast's name or screening label, never a work carrying one" in {
    Seq("LIVE VIEWING", "Live Viewing", "NT Live", "National Theatre").foreach(p => withClue(p)(NonMovieEventClassifier.isBroadcastLabel(p) shouldBe true))
    Seq("The Metamorphosis", "BTS WORLD TOUR 'ARIRANG' IN BUENOS AIRES", "Live", "Hamlet", "").foreach(p =>
      withClue(p)(NonMovieEventClassifier.isBroadcastLabel(p) shouldBe false))
  }
}

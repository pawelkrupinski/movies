package services.movies


import services.titles.FormatTags
import services.titles.TitleNormalizer

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.titles.TitleText.normalize
import services.titles.rules.{ExtraTitleRules, TitleRuleKey, TitleRules, TitleRuleSet}

import java.util.Locale
import tools.ThePoint.thePoint

/** Locks the behaviour of [[ExtraTitleRules]]. The "load-bearing" pair on each
 *  case is the gate: seed rules ALONE must NOT strip the banner (fail-before),
 *  seed + extras MUST (pass-after) — so a rule that silently stops matching is
 *  caught here, not in prod. */
class ExtraTitleRulesSpec extends AnyFlatSpec with Matchers {

  private val withExtras = TitleRuleSet(TitleRules.all ++ ExtraTitleRules.all)
  private val seedOnly   = TitleRules.ruleSet

  // ── programme prefixes: extracted as own row (display), stripped for query ──

  private val programmeCases = Seq(
    "Klub Konesera: Ojczyzna"                         -> ("Klub Konesera: ",                  "Ojczyzna"),
    "Kino Konesera: Drugie życie"                     -> ("Kino Konesera: ",                  "Drugie życie"),
    "KINO SENIORA | Ojczyzna"                         -> ("KINO SENIORA | ",                  "Ojczyzna"),
    "Pora dla Seniora: Ojczyzna"                      -> ("Pora dla Seniora: ",               "Ojczyzna"),
    "Wtorki dla Seniora: Młode matki"                 -> ("Wtorki dla Seniora: ",             "Młode matki"),
    "Filmowy Klub Seniora i Seniorki: OJCZYZNA"       -> ("Filmowy Klub Seniora i Seniorki: ", "OJCZYZNA"),
    "DKF Kropka: Riefenstahl"                         -> ("DKF Kropka: ",                     "Riefenstahl"),
    // Numbered festival edition, generic in the festival's NAME. The banner is the
    // whole '12. <name> Festiwal <words>: ' run; the quoted film survives it (a
    // fully-quoted title is deliberately left quoted — TMDB answers it fine).
    "12. Przeźrocza Festiwal Filmowy: \"Zmruż oczy\"" -> ("12. Przeźrocza Festiwal Filmowy: ", "\"Zmruż oczy\""),
    "12. Przeźrocza Festiwal Filmowy: \"Żywot Mateusza\"" -> ("12. Przeźrocza Festiwal Filmowy: ", "\"Żywot Mateusza\""),
    "DKF Człowiek w Zagrożeniu: Pociągi"              -> ("DKF Człowiek w Zagrożeniu: ",      "Pociągi"),
    "Klub Filmowy Urania: Młode matki"               -> ("Klub Filmowy Urania: ",            "Młode matki"),
    // Polish summer/holiday and family cycles found unresolved in the real PL corpus:
    // each banner kept a film off TMDB entirely ("Big Festivalowski: Zaproszenie" alone
    // covered 22 rows), because the query went out with the banner still attached.
    "Big Festivalowski: Zaproszenie"                  -> ("Big Festivalowski: ",              "Zaproszenie"),
    // Found by SearchQueryMarkersSpec over the recorded UK corpus: chain strands ahead of the film.
    "(4DX Rewind) Shrek"                              -> ("(4DX Rewind) ",                    "Shrek"),
    "Relaxed Screening: Forgotten Island"             -> ("Relaxed Screening: ",              "Forgotten Island"),
    "Horror Season 2026 Nosferatu"                    -> ("Horror Season 2026 ",              "Nosferatu"),
    "Big Festivalowski: Najgorszy człowiek na świecie" -> ("Big Festivalowski: ",             "Najgorszy człowiek na świecie"),
    "Lato w Lunie: Vaiana 2"                          -> ("Lato w Lunie: ",                   "Vaiana 2"),
    "Lato z Rafael Film: Amadeusz"                    -> ("Lato z Rafael Film: ",             "Amadeusz"),
    "Lato w Mieście 2026: Moon. Panda i ja"           -> ("Lato w Mieście 2026: ",            "Moon. Panda i ja"),
    "Lato z Młodymi Horyzontami: Arco"                -> ("Lato z Młodymi Horyzontami: ",     "Arco"),
    "Wakacyjne Środy z klasyką: Absolwent"            -> ("Wakacyjne Środy z klasyką: ",      "Absolwent"),
    "Wakacje w Kinie Orzeł: Vaiana 2"                 -> ("Wakacje w Kinie Orzeł: ",          "Vaiana 2"),
    "Filmowe popołudnie dla dzieci: Obóz sportowy"    -> ("Filmowe popołudnie dla dzieci: ",  "Obóz sportowy"),
    "Bajkowe poranki: Kicia Kocia na pikniku"         -> ("Bajkowe poranki: ",                "Kicia Kocia na pikniku"),
    "Rodzina w kinie: Vaiana 2"                       -> ("Rodzina w kinie: ",                "Vaiana 2"),
    "Filmy górskie: Arco"                             -> ("Filmy górskie: ",                  "Arco"),
    "Kino plenerowe: Amadeusz"                        -> ("Kino plenerowe: ",                 "Amadeusz"),
    "Klasyka na topie: Chinatown"                     -> ("Klasyka na topie: ",               "Chinatown"),
    "Klasyka na fali: Nagi instynkt"                  -> ("Klasyka na fali: ",                "Nagi instynkt"),
    "Buñuel: niech żyją kajdany! Viridiana"           -> ("Buñuel: niech żyją kajdany! ",     "Viridiana"),
    "Ciekawi Świata: Arek.Mama.Panorama"              -> ("Ciekawi Świata: ",                 "Arek.Mama.Panorama"),
    "Klub Filmowy Żółty Fotel: Chronologia wody"     -> ("Klub Filmowy Żółty Fotel: ",       "Chronologia wody"),
    "Kino Dostępne: Drugie życie"                     -> ("Kino Dostępne: ",                  "Drugie życie"),
    "Filmoterapia z Inspirą: Drugie życie"            -> ("Filmoterapia z Inspirą: ",         "Drugie życie"),
    "Portret Kobiety: Takie jest życie"               -> ("Portret Kobiety: ",               "Takie jest życie"),
    // Second-wave (2026-06-18) retrospective / classics prefixes.
    "WAJDA: re-wizje: Brzezina"                        -> ("WAJDA: re-wizje: ",               "Brzezina"),
    "WAJDA: re- wizje: CZŁOWIEK Z MARMURU"             -> ("WAJDA: re- wizje: ",              "CZŁOWIEK Z MARMURU"),
    "Klasyka na TOPie: Podziemny krąg"                 -> ("Klasyka na TOPie: ",              "Podziemny krąg"),
    "Klasyka na TOPie na Dzień Ojca: Rambo: Pierwsza krew." -> ("Klasyka na TOPie na Dzień Ojca: ", "Rambo: Pierwsza krew."),
    "Klasyka w kinie Atlantic: Zawieście czerwone latarnie" -> ("Klasyka w kinie Atlantic: ", "Zawieście czerwone latarnie"),
    // the strand under another venue's name: no rule names one venue
    "Klasyka w kinie Muza: Casablanca"                 -> ("Klasyka w kinie Muza: ",           "Casablanca"),
    "17. PRZEGLĄD NOWEGO KINA FRANCUSKIEGO: Fałszerz stulecia" -> ("17. PRZEGLĄD NOWEGO KINA FRANCUSKIEGO: ", "Fałszerz stulecia"),
    // Third-wave (2026-06-19) audience / club programme prefixes.
    "Bezpieczne wakacje: Fleak. Futrzak i ja"         -> ("Bezpieczne wakacje: ",             "Fleak. Futrzak i ja"),
    "Skocz z Bajtlem do kina: Ojczyzna"               -> ("Skocz z Bajtlem do kina: ",        "Ojczyzna"),
    "KMW: Kurozając i świątynia Świstaka"             -> ("KMW: ",                             "Kurozając i świątynia Świstaka"),
    "KF Ambasada: Hannah i jej siostry"               -> ("KF Ambasada: ",                     "Hannah i jej siostry"),
    "KF Ambasada: Trzy kolory: Czerwony"              -> ("KF Ambasada: ",                     "Trzy kolory: Czerwony"),
    "Seans filmowy dla rodziców: Ojczyzna"            -> ("Seans filmowy dla rodziców: ",      "Ojczyzna"),
    // Fourth-wave (2026-06-20) club / audience programme prefixes.
    "Kino seniora: Takie jest życie"                  -> ("Kino seniora: ",                    "Takie jest życie"),
    "Kino Seniora - 500 Mil"                          -> ("Kino Seniora - ",                   "500 Mil"),
    "Fregata dla Seniorów: Ojczyzna"                  -> ("Fregata dla Seniorów: ",            "Ojczyzna"),
    "Janosik Dzieciom: Minionki i straszydła"         -> ("Janosik Dzieciom: ",                "Minionki i straszydła"),
    "Janosik Szkrabom: Reksio i paw"                  -> ("Janosik Szkrabom: ",                "Reksio i paw"),
    "Najlepsze z najgorszych: Sarnie żniwo"           -> ("Najlepsze z najgorszych: ",         "Sarnie żniwo"),
    "CZŁOWIEK NA PIERWSZYM PLANIE: Takie jest życie"  -> ("CZŁOWIEK NA PIERWSZYM PLANIE: ",     "Takie jest życie"),
    "Męskie Kino na Dzień Ojca: Czas Apokalipsy"      -> ("Męskie Kino na Dzień Ojca: ",       "Czas Apokalipsy"),
    "Kobieta Pełna Życia: Książę"                     -> ("Kobieta Pełna Życia: ",             "Książę"),
    // Fifth-wave (2026-06-20) dated summer-cinema strand. The trailing '(1984)'
    // is a Canonical-only strip, so it stays in the query — TMDB resolves it.
    "KINO LETNIE 2026: Amadeusz (1984)"               -> ("KINO LETNIE 2026: ",                "Amadeusz (1984)"),
    "KINO LETNIE 2026: Requiem dla snu (2000)"        -> ("KINO LETNIE 2026: ",                "Requiem dla snu (2000)"),
    // Eighth-wave (2026-06-20) festival / audience / club colon prefixes.
    "TNKF: Guru"                                      -> ("TNKF: ",                            "Guru"),
    "Przegląd Nowego Kina Francuskiego: Obcy"         -> ("Przegląd Nowego Kina Francuskiego: ", "Obcy"),
    "Rok z Marilyn Monroe: Słomiany wdowiec"          -> ("Rok z Marilyn Monroe: ",            "Słomiany wdowiec"),
    "Rodzina w kinie: Kicia Kocia w podróży"          -> ("Rodzina w kinie: ",                 "Kicia Kocia w podróży"),
    "Tani wtorek: OJCZYZNA"                           -> ("Tani wtorek: ",                     "OJCZYZNA"),
    "Filmowe popołudnie dla dzieci: Złoto"            -> ("Filmowe popołudnie dla dzieci: ",   "Złoto"),
    "Klasyk w kinie: Milczenie owiec"                 -> ("Klasyk w kinie: ",                  "Milczenie owiec"),
    "Seans Przyjazny Sensorycznie: Willow i tajemniczy las" -> ("Seans Przyjazny Sensorycznie: ", "Willow i tajemniczy las"),
    "FIESTA KINA HISZPAŃSKIEGO: Prawo pożądania"      -> ("FIESTA KINA HISZPAŃSKIEGO: ",       "Prawo pożądania"),
    // Chain decoration banners promoted from per-cinema seeds (were TitleRules
    // cleanTitle strips): now GLOBAL query-only, so any cinema's copy resolves the
    // base film while the decorated screening keeps its own display row.
    "Kino na obcasach: Zaproszenie"                   -> ("Kino na obcasach: ",                "Zaproszenie"),
    "Ladies Night - Narodziny gwiazdy"                -> ("Ladies Night - ",                   "Narodziny gwiazdy"),
    "Kolekcja Mamoru Hosody: O dziewczynie skaczącej przez czas" -> ("Kolekcja Mamoru Hosody: ", "O dziewczynie skaczącej przez czas"),
    "DZIEŃ DZIECKA W APOLLO - Drzewo Magii"           -> ("DZIEŃ DZIECKA W APOLLO - ",         "Drzewo Magii"),
    // …and the same banner under any other venue's name: the rule names no venue.
    "DZIEŃ DZIECKA W MUZIE - Drzewo Magii"            -> ("DZIEŃ DZIECKA W MUZIE - ",          "Drzewo Magii"),
    // Sixteenth-wave (2026-07-06) TMDB-no-match audit: the dot separator variant
    // of the existing 'Klasyk w kinie:' colon strand. (WSP: is a search-only strip
    // — see searchStripCases — so the all-caps acronym isn't re-cased on display.)
    "Klasyk w kinie. Milczenie owiec"                 -> ("Klasyk w kinie. ",                  "Milczenie owiec"),
    // Seventeenth-wave (2026-07-09) retrospective / festival-replay prefixes. Each
    // reveals a TMDB-resolvable film; the Radu Jude '(YYYY)' stays in the query (a
    // Canonical-only strip), the resolver reads it as the lookup year (cf. the
    // KINO LETNIE cases above). '(przedpremierowo)' stays too — `SepChars` excludes
    // parens, so the seed przedpremiera-suffix can't reach it; the resolver's
    // trailing-paren deDecorate drops it at lookup time.
    "Radu Jude. Retrospektywa: Aferim! (2015)"        -> ("Radu Jude. Retrospektywa: ",        "Aferim! (2015)"),
    "Mikrofeminizacje: Pejzaż w kolorze sepii (przedpremierowo)" -> ("Mikrofeminizacje: ",     "Pejzaż w kolorze sepii"),
    "Replika KFF: Magic Hour"                         -> ("Replika KFF: ",                     "Magic Hour"),
    "Replika Młodzi i Film: La petite mort"           -> ("Replika Młodzi i Film: ",           "La petite mort"),
    // Twenty-third wave (2026-08-29), from the Poland convergence leg's identification
    // gap. Each banner is a shape a sibling rule just fails to reach: the festival year
    // follows the NAME rather than leading as an ordinal; the ladies' programme is
    // prefixed here where the existing rule only strips a suffix; and the discussion
    // strand carries two banner segments, both named in full.
    "Avant Art. Festival 2026: David Lynch, une énigme à Hollywood" ->
      ("Avant Art. Festival 2026: ", "David Lynch, une énigme à Hollywood"),
    "Avant Art. Festiwal 2026: Ellis Park"            -> ("Avant Art. Festiwal 2026: ",        "Ellis Park"),
    // The 'KLAPS / ' house brand in front of these comes off in the per-cinema tier
    // (below) — it has to, because the seed slash rule would otherwise have thrown the
    // film away long before any rule in ExtraTitleRules ran.
    "Kino Kobiet: Jak żyć, żeby nie zwariować"        -> ("Kino Kobiet: ",                     "Jak żyć, żeby nie zwariować"),
    "KINO KOBIET: Przepis na święta"                  -> ("KINO KOBIET: ",                     "Przepis na święta"),
    // 'Spotkania O! złości: ' in front of this comes off in the SEED meeting-cycle rule,
    // which stops at the first colon; this is the inner banner it leaves behind.
    "czułe kino: W głowie się nie mieści 2"           -> ("czułe kino: ",                      "W głowie się nie mieści 2"),
    // Twenty-fifth wave (2026-09-14) audit of the PL/US tmdbId:null corpus.
    "Akademia Kina Światowego: Ema"                   -> ("Akademia Kina Światowego: ",        "Ema"),
    "Akademia Kina Światowego: Ciche światło"         -> ("Akademia Kina Światowego: ",        "Ciche światło"),
    // Colon-less 'WAJDA re-wizje:' — the seed xtra-pp-wajda-rewizje needs 'WAJDA:'.
    "WAJDA re-wizje: Brzezina"                        -> ("WAJDA re-wizje: ",                  "Brzezina"),
    "WAJDA Re-wizje: BEZ ZNIECZULENIA (178)"           -> ("WAJDA Re-wizje: ",                  "BEZ ZNIECZULENIA (178)"),
    // Kino za Rogiem's director retrospective — some rows compile two shorts with
    // a bare '+' (not a single resolvable title even stripped), but the banner
    // strip itself is unambiguous, same precedent as Radu Jude/WAJDA above.
    "3 Wieczory: KIEŚLOWSKI. Krótki film o zabijaniu" -> ("3 Wieczory: KIEŚLOWSKI. ",           "Krótki film o zabijaniu"),
    "3 Wieczory: KIEŚLOWSKI. Amator+Refren"           -> ("3 Wieczory: KIEŚLOWSKI. ",           "Amator+Refren"),
    // Alamo Drafthouse (US) recurring house strands.
    "TERROR TUESDAY: THE THING (1982)"                -> ("TERROR TUESDAY: ",                  "THE THING (1982)"),
    "TERROR TUESDAY: ALLIGATOR"                       -> ("TERROR TUESDAY: ",                  "ALLIGATOR"),
    "SHOWTUNE SUNDAYS: CABARET (1972)"                -> ("SHOWTUNE SUNDAYS: ",                 "CABARET (1972)"),
    "SHOWTUNE SUNDAYS: LITTLE SHOP OF HORRORS (1986)" -> ("SHOWTUNE SUNDAYS: ",                 "LITTLE SHOP OF HORRORS (1986)"),
    // Venues moved off Filmweb 2026-09-27 (prod rows that never resolved).
    "Z klasą do kina: Lalka"                          -> ("Z klasą do kina: ",                  "Lalka"),
    "Wtorek z klasyką: Asterix i Obelix: Misja Kleopatra" -> ("Wtorek z klasyką: ",             "Asterix i Obelix: Misja Kleopatra"),
    "KADR JUNIOR: Toy Story 5"                        -> ("KADR JUNIOR: ",                      "Toy Story 5"),
    "MUZA JUNIOR: Toy Story 5"                        -> ("MUZA JUNIOR: ",                      "Toy Story 5"),
    "WAJDA: re-wizje: BEZ ZNIECZULENIA"               -> ("WAJDA: re-wizje: ",                  "BEZ ZNIECZULENIA")
  )

  // Kino Sokolnia (Kępno) types the Wajda retrospective IN FRONT of a slash. The
  // seed's slash strip keeps the part before " / " — the banner — and drops the
  // film, so this banner must fold before it. The director tail ("… reż. Andrzej Wajda") is off by then: intake
  // reads it into the listing's director (TitleFacts).
  private val sokolniaWajda = services.titles.TitleFacts.rulesFor(models.Country.Poland).peel("„WAJDA: re-wizje” 2026 / KRAJOBRAZ PO BITWIE (1970) reż. Andrzej Wajda").title

  // An id names one rule: a second rule under it reads as the first wherever a rule is named (an override, a report,
  // the rule store), and two strands added a day apart each brought their own copy.
  "ExtraTitleRules" should "give every rule an id of its own" in {
    val ids = services.titles.rules.ExtraTitleRules.all.map(_.id)
    thePoint {
      ids.diff(ids.distinct).distinct shouldBe empty
    }
  }

  it should "strip a quoted banner that sits before a slash, keeping the film after it" in {
    thePoint {
      withExtras.search(sokolniaWajda) shouldBe "KRAJOBRAZ PO BITWIE (1970)"
      withExtras.programmePrefix(sokolniaWajda) shouldBe Some("„WAJDA: re-wizje” 2026 / ")
      withClue("seed rules alone keep the banner and drop the film: ")(
        seedOnly.search(sokolniaWajda) shouldBe "„WAJDA: re-wizje” 2026")
    }
  }

  "ExtraTitleRules programme prefixes" should "extract the banner for the display row" in {
    thePoint {
      programmeCases.foreach { case (in, (banner, _)) =>
        withClue(s"programmePrefix('$in'): ")(withExtras.programmeBanner(in) shouldBe Some(banner))
      }
    }
  }

  it should "strip the banner for the external-API query" in {
    thePoint {
      programmeCases.foreach { case (in, (_, query)) =>
        withClue(s"search('$in'): ")(withExtras.query(in) shouldBe query)
      }
    }
  }

  it should "be load-bearing — the seed rules alone leave the banner in place" in {
    thePoint {
      programmeCases.foreach { case (in, _) =>
        withClue(s"seedOnly.search('$in') should be unchanged: ")(seedOnly.search(in) shouldBe in)
        withClue(s"seedOnly.programmePrefix('$in'): ")(seedOnly.programmePrefix(in) shouldBe None)
      }
    }
  }

  // ── search-only strips: row kept, query fixed ──────────────────────────────

  private val searchStripCases = Seq(
    "Bullitt. Amerykańska klasyka od Warner Bros."       -> "Bullitt",
    "Co się zdarzyło Baby Jane. Amerykańska klasyka od Warner Bros." -> "Co się zdarzyło Baby Jane",
    "Ojczyzna_DKF"                     -> "Ojczyzna",
    // Found by SearchQueryMarkersSpec over the recorded PL / UK / US / DE / ES corpora (2026-10-04).
    "Lalka - Seans Seniora"                                    -> "Lalka",
    "Czas, który nie nadszedł-seans psychologiczny"            -> "Czas, który nie nadszedł",
    "Absolwent | seans DKF Projekcja"                          -> "Absolwent",
    "Najlepsza owsianka na świecie | Pokazy z okazji Międzynarodowego Dnia Owsianki!" -> "Najlepsza owsianka na świecie",
    "Nosferatu - Symfonia Grozy. Pokaz z muzyką na żywo"       -> "Nosferatu - Symfonia Grozy",
    "Pokaz przedpremierowy • Nikt nie wie"                     -> "Nikt nie wie",
    "Mały Kinematograf: seans przedpremierowy • Tajemnica śpiewających ptaków" -> "Tajemnica śpiewających ptaków",
    "Róża (przedpremierowo)"                                   -> "Róża",
    "Lalka premiera!"                                          -> "Lalka",
    "Pasażerka - premiera książki, pokaz filmu"                -> "Pasażerka",
    "LALKA - audiodeskrypcją (na słuchawki), napisy dla osób nie(do)słyszących i PJM" -> "LALKA",
    "Lalka Film PL"                                            -> "Lalka",
    "Lalka (+ ENG sub)"                                        -> "Lalka",
    "Chłopiec i czapla | Poniedziałki ze Studiem Ghibli"       -> "Chłopiec i czapla",
    "Projekt TATO. Pokaz specjalny filmu “Kandydaci śmierci”"  -> "Kandydaci śmierci",
    "Arrietty (4K Restoration)"                                -> "Arrietty",
    "Rocky (50th Anniversary 4K Restoration)"                  -> "Rocky",
    "Cabin Fever 4K Director's Cut"                            -> "Cabin Fever",
    "Dune: Part Three - The IMAX Experience"                   -> "Dune: Part Three",
    "La Odisea: The IMAX Experience"                           -> "La Odisea",
    "A Beautiful Planet - Ein IMAX 3D-Erlebnis"                -> "A Beautiful Planet",
    "Avengers: Doomsday RealD 3D Fan Event"                    -> "Avengers: Doomsday",
    "Festive Fun with Peppa Cinema Experience"                 -> "Festive Fun with Peppa",
    "Festive Fun with Peppa Pig Cinema Experince"              -> "Festive Fun with Peppa Pig",
    "Peppa Meets the Baby - The Cinema Experience"             -> "Peppa Meets the Baby",
    // Found by SearchQueryMarkersSpec over the recorded US / UK corpora (2026-10-05).
    "Live Q&A: Mourning Dove"                                  -> "Mourning Dove",
    "Live Q&A: It's Just Business"                             -> "It's Just Business",
    "NAZA with Live Q&A"                                       -> "NAZA",
    "Big Shark-Seans specjalny"                                -> "Big Shark",
    "Giulietta i duchy - seans filmu"                          -> "Giulietta i duchy",
    "Góra mocy- seans przyjazny sensorycznie"                  -> "Góra mocy",
    "Psi Patrol i dinozaury - PRZEDPREMIERA!"                  -> "Psi Patrol i dinozaury",
    "Dzień Tove Jansson. Pokaz specjalny – Księga lata"        -> "Księga lata",
    // Kino Kosmos's restoration gala (recorded:pl, 2026-10-10).
    "Człowiek znikąd | uroczysty pokaz odrestaurowanego filmu"  -> "Człowiek znikąd",
    // Kino Bajka Kluczbork's anniversary screenings (recorded:pl, 2026-10-09).
    "POKAZ SPECJALNY Z OKAZJI 10 - LECIA REAKTYWACJI KINA BAJKA: Róża" -> "Róża",
    "POKAZ SPECJALNY Z OKAZJI 10 - LECIA REAKTYWACJI KINA BAJKA: Czas, który nie nadszedł" -> "Czas, który nie nadszedł",
    "Pokazy specjalne. 35 lat od premiery! Terminator 2: Dzień Sądu" -> "Terminator 2: Dzień Sądu",
    "Big Shark, PREMIERA"                                      -> "Big Shark",
    "Do utraty tchu | Rekonstrukcja 4K | Prelekcja Przed Seansem" -> "Do utraty tchu",
    "Pokaz filmu \"Pejzaż w kolorze sepii\" i rozmowa z reżyserem Keiem Ishikawą" -> "Pejzaż w kolorze sepii",
    "Cała Polska zdobywa Rysy - przedpremiera filmu „Arek. Mama. Panorama”" -> "Arek. Mama. Panorama",
    "Czytając Lolitę w Teheranie | DKF" -> "Czytając Lolitę w Teheranie",
    "OJCZYZNA - DKF KOT"               -> "OJCZYZNA",
    "DRUGIE ŻYCIE - DKF III W"         -> "DRUGIE ŻYCIE",
    "Pociągi - dyskusyjny klub filmowy" -> "Pociągi",
    "Ojczyzna | PRZEDPREMIERA"         -> "Ojczyzna",
    // Found by SearchQueryMarkersSpec over the 08-06 corpus (NCKF, Kino na Boku, Kinematograf).
    "Przypadek - seans"                                               -> "Przypadek",
    "Vincent. Legenda oceanu- seans"                                  -> "Vincent. Legenda oceanu",
    "Przypadek – seans"                                               -> "Przypadek",
    "Człowiek z marmuru: pokaz"                                       -> "Człowiek z marmuru",
    "Pokaz specjalny – Księga lata"                                   -> "Księga lata",
    "Takie jest życie - przedpremiera" -> "Takie jest życie",
    "Drugie życie | przedpremierowo"   -> "Drugie życie",
    "Przedpremiera | Ojczyzna"         -> "Ojczyzna",
    "PRZEDPREMIERA: Wielki łuk"        -> "Wielki łuk",
    "Młode matki *AD"                  -> "Młode matki",
    // Festival / retrospective banners (Kinoteka + the Fellini cycle), real
    // corpus strings. Display row kept (searchTitle), query stripped to the film.
    "WTF Fest | Crash"                                          -> "Crash",
    "WTF Fest | Setki bobrów"                                   -> "Setki bobrów",
    "Ból i blask | 6 razy Pedro"                                -> "Ból i blask",
    "Lawrence z Arabii | Kino cyrkularne EXTRA"                 -> "Lawrence z Arabii",
    "Federico Fellini: ciao a tutti! – Osiem i pół"             -> "Osiem i pół",
    "FEDERICO FELLINI: ciao a tutti!: Wałkonie"                 -> "Wałkonie",
    "Federico Fellini: GIULIETTA I DUCHY"                       -> "GIULIETTA I DUCHY",
    "Noce Cabirii (1957) | FEDERICO FELLINI: ciao a tutti!"     -> "Noce Cabirii (1957)",
    "WAŁKONIE – przegląd FEDERICO FELLINI: ciao a tutti!"       -> "WAŁKONIE",
    // Second-wave (2026-06-18) classics / retrospective / cycle suffixes.
    "Chinatown | 10/10 Klasyka filmowa"                         -> "Chinatown",
    "Stowarzyszenie Umarłych Poetów | 10/10 Klasyka filmowa"    -> "Stowarzyszenie Umarłych Poetów",
    "CZŁOWIEK Z MARMURU | WAJDA: re- wizje. Przegląd filmów Andrzeja Wajdy w 100. rocznicę urodzin" -> "CZŁOWIEK Z MARMURU",
    "CZŁOWIEK Z MARMURU\\ Wajda: re-wizje"                      -> "CZŁOWIEK Z MARMURU",
    "Guru | Przegląd Nowego Kina Francuskiego"                  -> "Guru",
    "Guru (org. Gourou) 17. edycja Przeglądu Nowego Kina Francuskiego" -> "Guru",
    "Donnie darko – amerykańska klasyka"                        -> "Donnie darko",
    "Co się zdarzyło baby jane? – amerykańska klasyka"          -> "Co się zdarzyło baby jane?",
    "Najważniejsze to kochać – żuławski. Kino ekstazy"          -> "Najważniejsze to kochać",
    "Opętanie | ŻUŁAWSKI. KINO EKSTAZY"                         -> "Opętanie",
    "Salto | Poniedziałki z Konwickim: pisarz – scenarzysta – reżyser" -> "Salto",
    "Truposz // JIM JARMUSCH"                                   -> "Truposz",
    // Third-wave (2026-06-19) retrospective / series prefixes + decoration suffixes.
    "Pedro Almodóvar: Kolory emocji - Matador"                  -> "Matador",
    "Pedro Almodóvar: Kolory emocji - Matki równoległe"         -> "Matki równoległe",
    "Wielka Sztuka w Kinoteatrze Rialto - Velázquez i jego tajemnica" -> "Velázquez i jego tajemnica",
    "SZTUKA W CENTRUM. NOWOŚCI 2026 | Caravaggio. Arcydzieła niepokornego geniusza" -> "Caravaggio. Arcydzieła niepokornego geniusza",
    "Lekcje Filmowe - Nić widmo"                                -> "Nić widmo",
    "Lekcje Filmowe - Śniadanie u Tiffany'ego"                  -> "Śniadanie u Tiffany'ego",
    "Art Beats: Rafael. Młody geniusz"                          -> "Rafael. Młody geniusz",
    "Wajda. Brzezina"                                           -> "Brzezina",
    "Wajda. Kronika wypadków miłosnych"                         -> "Kronika wypadków miłosnych",
    "Konwicki: Dolina Issy (1982)"                              -> "Dolina Issy (1982)",
    "Pokaz przedpremierowy: minionki i straszydła"             -> "minionki i straszydła",
    "Światłoczuła: II Jarociński Festiwal Filmowy dla Dzieci i Młodzieży" -> "Światłoczuła",
    "STRAŻNICZKA SMOKÓW: II Jarociński Festiwal Filmowy dla Dzieci i Młodzieży" -> "STRAŻNICZKA SMOKÓW",
    "LARP. Miłość, trolle i inne questy. : II Jarociński Festiwal Filmowy dla Dzieci i Młodzieży" -> "LARP. Miłość, trolle i inne questy",
    "Ida - przegląd filmów Pawła Pawlikowskiego"               -> "Ida",
    "Zimna wojna - przegląd filmów Pawła Pawlikowskiego"       -> "Zimna wojna",
    "Pomoc domowa- kino dla kobiet"                            -> "Pomoc domowa",
    "Mickey i nicky – kino dla seniora"                        -> "Mickey i nicky",
    "Zaproszenie - Kino Kobiet"                                -> "Zaproszenie",
    "Niesamowite przygody skarpetek 3 - KNTJ"                  -> "Niesamowite przygody skarpetek 3",
    "Opętanie – pokaz specjalny na 60. Urodziny kina zamek"    -> "Opętanie",
    "Mistrzynie | POKAZ PRZEDPREMIEROWY"                       -> "Mistrzynie",
    "Lawa – Tadeusz Konwicki"                                  -> "Lawa",
    "Brzezina - Andrzej Wajda o filmie"                        -> "Brzezina",
    // Fourth-wave (2026-06-20) director DOT prefixes + cross-cinema decoration suffixes.
    "Fellini. Giulietta i duchy"                               -> "Giulietta i duchy",
    "Fellini. Noce Cabirii | KF Ambasada"                      -> "Noce Cabirii",
    "Fellini. Wałkonie"                                        -> "Wałkonie",
    "Hosoda. Wilcze dzieci"                                    -> "Wilcze dzieci",
    "Hosoda. Summer Wars"                                      -> "Summer Wars",
    "Konwicki. Ostatni dzień lata"                             -> "Ostatni dzień lata",
    "Konwicki. Salto"                                          -> "Salto",
    "Ojczyzna | Wtorek Seniora"                                -> "Ojczyzna",
    "Takie jest życie_FKS"                                     -> "Takie jest życie",
    "Posłani | FKS"                                            -> "Posłani",
    "Milczenie owiec - pokazy specjalne"                       -> "Milczenie owiec",
    "Silver | Wakacje z dokumentem"                            -> "Silver",
    // Fifth-wave (2026-06-20) audit of the TMDB-no-match corpus.
    // Ukrainian-language version markers (bare-space, dot, parenthesised, and the
    // English 'ukrainian' spelling). Query-only strip — the row stays its own (the
    // canonical UA exclusion below keeps the key) but resolves the base film.
    "Toy Story 5 ukraiński dubbing"                            -> "Toy Story 5",
    "Odyseja ukraiński dubbing"                                -> "Odyseja",
    "Straszny film. Ukrainian dubbing"                         -> "Straszny film",
    "Minionki i straszydła (ukraiński dubbing)"                -> "Minionki i straszydła",
    // Clubless 'DKF - / DKF:' prefix + the 'Filmowy Klub Seniora -' dash variant.
    "DKF - Drugie życie"                                       -> "Drugie życie",
    "DKF: Czytając Lolitę w Teheranie"                         -> "Czytając Lolitę w Teheranie",
    // …including with no space after the colon, which is how the MOK Kędzierzyn
    // box office types it ("Chemik-DKF:Orły Republiki"). Without this the query
    // went out as "Dkf:orły republiki" and the screening resolved to nothing.
    "DKF:Orły Republiki"                                       -> "Orły Republiki",
    "Filmowy Klub Seniora - Drugie życie"                      -> "Drugie życie",
    "Tajny agent | Filozoficzny Klub Filmowy"                  -> "Tajny agent",
    // Sixth-wave (2026-06-20). Studio-attribution strip, re-release banner, and a
    // restoration-print director suffix — each verified to leave a query that
    // resolves on TMDB. (The seed already strips '. Wersja zremasterowana', so the
    // prod query for the ~30 Multikino rows is already 'Żywot Briana Grupy Monty
    // Pythona'; this rule removes the studio tail so it resolves to TMDB 583.)
    "Żywot Briana Grupy Monty Pythona"                         -> "Żywot Briana",
    "Żywot Briana - PONOWNIE NA WIELKIM EKRANIE"               -> "Żywot Briana",
    "Chungking Express  - Wong Kar Wai 4K"                     -> "Chungking Express",
    // The seed anniversary-suffix strip anchors right after 'rocznica'; a trailing
    // 'premiery' word (Multikino's phrasing) survived it and split the fold —
    // duplicate Harry Potter card on /poznan/ (Multikino Stary Browar).
    "Harry Potter i kamień filozoficzny. 25. rocznica premiery" -> "Harry Potter i kamień filozoficzny",
    // Seventh-wave (2026-06-20) quoted cycle/series banners.
    // (a) '"<cycle>" - <film>' — quoted banner prefix, film after the dash. The
    // trailing '(2001)' is a Canonical-only strip, so it stays in the query (TMDB
    // resolves it), same as the KINO LETNIE '(1984)' precedent.
    "\"Kultowe Wakacje\" - Amelia (2001)"                      -> "Amelia (2001)",
    "\"Kultowe Wakacje\" - Milczenie Owiec"                    -> "Milczenie Owiec",
    // (b) '"<film>" w ramach cyklu <cycle>' — quoted film, descriptor tail dropped
    // (the standalone '— 2025' year column the listing glues on is swallowed too).
    "\"Drugie życie\" w ramach cyklu SWPS    —    2025"        -> "Drugie życie",
    "\"Drugie życie\" w ramach cyklu SWPS"                     -> "Drugie życie",
    // Eighth-wave (2026-06-20) pipe/paren decoration suffixes.
    "Drugie życie | Kino przy herbatce"                        -> "Drugie życie",
    "Frances Ha | Teleskop"                                    -> "Frances Ha",
    "Fisher King | Lato z Robinem Williamsem"                  -> "Fisher King",
    "Stowarzyszenie umarłych poetów | Lato z Robinem Williamsem" -> "Stowarzyszenie umarłych poetów",
    "Erupcja | Kinoteka dla Rodziców"                          -> "Erupcja",
    "Projekt Hail Mary | Kinoteka dla rodzica"                 -> "Projekt Hail Mary",
    "Erupcja | Muza dla rodziców"                              -> "Erupcja",
    "Matador | Fiesta Kina Hiszpańskiego"                      -> "Matador",
    "Matador – fiesta kina hiszpańskiego: almodóvar/ banderas" -> "Matador",
    "Prawo pożądania | Fiesta Kina Hiszpańskiego"              -> "Prawo pożądania",
    "Santa Sangre | AMONDO GRINDHOUSE"                         -> "Santa Sangre",
    "Erupcja (pokaz jednorazowy)"                              -> "Erupcja",
    "Ojczyzna (pokaz przedpremierowy)"                         -> "Ojczyzna",
    "Zawieście czerwone latarnie (pokaz jednorazowy)"          -> "Zawieście czerwone latarnie",
    "K-Popowe Łowczynie Demonów (seans z napisami karaoke)"    -> "K-Popowe Łowczynie Demonów",
    // Quoted FILM whose tail is a banner — the inverse of the cycle-dash shape.
    "\"Backrooms. Bez wyjścia\" - UROCZYSTA POLSKA PREMIERA"   -> "Backrooms. Bez wyjścia",
    "\"Drugie życie\" | specjalny pokaz w ramach cyklu dziewiarskiego OCZKO NA FILM" -> "\"Drugie życie\"",  // quotes kept, as "Naza" - pokaz specjalny: the search issues the bare form too
    "\"Wędrówka na północ\" pokaz przedpremierowy w ramach cyklu Spotkania Filozoficzne" -> "Wędrówka na północ",
    // Tenth-wave (2026-06-23) programme/cycle prefixes + decoration suffixes.
    "LATO’26. Wakacje z Klasyką Kina - Casablanca"            -> "Casablanca",
    "LATO 2026. Wakacje z Klasyką Kina - Mulholland Drive"    -> "Mulholland Drive",
    "Wakacje dla dzieci: Pucio"                               -> "Pucio",
    "LATO w LUNIE | Drzewo magii"                             -> "Drzewo magii",
    "LATO w MUZIE | Drzewo magii"                             -> "Drzewo magii",
    "Wielka Sztuka w Kinoteatrze Bałtyk - Klimt i Schiele"    -> "Klimt i Schiele",
    "Kino dla Kobiet: Drugie życie"                           -> "Drugie życie",
    "Babski czwartek: Czytając Lolitę w Teheranie"           -> "Czytając Lolitę w Teheranie",
    "Kobiece Wieczory w Kino Cafe: Zupa nic"                  -> "Zupa nic",
    "Kobiece Wieczory w Kino Oskard: Zupa nic"                -> "Zupa nic",
    "Wieczory filmowe na boku | Zaproszenie"                  -> "Zaproszenie",
    "Klasyka na fali: Lot nad kukułczym gniazdem"            -> "Lot nad kukułczym gniazdem",
    "Klasyka w Kulturze: La Strada"                          -> "La Strada",
    "Klasyka w NCKF: Przekleństwa niewinności"               -> "Przekleństwa niewinności",
    "Klasyka w Muzie: La Strada"                             -> "La Strada",
    "FILMY Z LEKTOREM - Poprzednie życie"                    -> "Poprzednie życie",
    "ŚMIECH PRZEZ ŁZY: Wesele"                               -> "Wesele",
    "Andrzej Wajda. Dziedzictwo Mistrza: Popiół i diament"  -> "Popiół i diament",
    "MIĘDZYNARODOWY KONKURS FILMÓW PEŁNOMETRAŻOWYCH - ALLAH IS NOT OBLIGED" -> "ALLAH IS NOT OBLIGED",
    // The same banner in the cinema's mixed/lower case — the `(?iu)` flag must fold
    // the Polish diacritics (Ę/Ó/Ł/Ż) so the lower-case spelling strips too. This is
    // the exact prod-queue form that kept a 'the square' ResolveTmdb task retrying.
    "Międzynarodowy konkurs filmów pełnometrażowych - the square" -> "the square",
    "Międzynarodowy konkurs filmów pełnometrażowych - The square" -> "The square",
    "Supergirl tani poniedziałek"                            -> "Supergirl",
    "Toy story 5 tani poniedziałek"                          -> "Toy story 5",
    "Supergirl 2D"                                           -> "Supergirl",
    // Eleventh-wave (2026-06-23) containment-derived strips (inner film is rated).
    "Maraton: Powrót do przyszłości"                         -> "Powrót do przyszłości",
    "Spotkania Filmowe | Ojczyzna"                           -> "Ojczyzna",
    "Psychoanalityczne Spotkania Filmowe „W głębi”: Czytając Lolitę w Teheranie" -> "Czytając Lolitę w Teheranie",
    "Classy Monday - Rambo: Pierwsza krew"                   -> "Rambo: Pierwsza krew",
    "19. FGA: Szepty lasu"                                   -> "Szepty lasu",
    "BKF #53 Chronologia wody"                               -> "Chronologia wody",
    "Niedziela z Dokumentem: Dziecko z pyłu"                 -> "Dziecko z pyłu",
    "70-lecie Wydawnictwa Poznańskiego: Wędrówka na północ"  -> "Wędrówka na północ",
    "BACKROOMS. BEZ WYJŚCIA - Młodzieżowy Klub Filmowy LEŻAK" -> "BACKROOMS. BEZ WYJŚCIA",
    "Backrooms. Bez wyjścia I 2D I"                          -> "Backrooms. Bez wyjścia",
    "Rozmowa. Ostatni seans"                                 -> "Rozmowa",
    "Werdykt czwartek konesera"                              -> "Werdykt",
    "Człowiek z marmuru. Spotkanie z Michałem Tarkowskim"    -> "Człowiek z marmuru",
    "Sprawiedliwość owiec - Filmoteka Dojrzałego Człowieka"  -> "Sprawiedliwość owiec",
    "Zaproszenie - przepdremiera"                            -> "Zaproszenie",
    "Toy Story 5- 2D Dubbing PL"                             -> "Toy Story 5",
    // A lecture before the screening, after a dash or a pipe (Kino Rialto, 2026-09): the suffix
    // made TMDB's search miss the film, and director + year landed on Munk's OTHER 1957 film.
    "EROICA - przed filmem wykład prof. Marka Hendrykowskiego" -> "EROICA",
    "Giulietta i duchy | przed filmem wykład prof. Marka hendrykowskiego" -> "Giulietta i duchy",
    // Twelfth-wave (2026-06-25) programme/series prefixes + a Silesian-dub suffix.
    // The 'Przegląd filmów <reż> - <film>' PREFIX (the existing rule only caught the
    // SUFFIX form 'Ida - przegląd filmów Pawła Pawlikowskiego').
    "Przegląd filmów Andrzeja Wajdy - Ziemia obiecana"       -> "Ziemia obiecana",
    "Przegląd filmów andrzeja wajdy - człowiek z marmuru"    -> "człowiek z marmuru",
    "Filmowe wakacje za Rogiem: Koszmarek"                   -> "Koszmarek",
    "Filmowe wakacje za Rogiem:  Pies i robot"               -> "Pies i robot",
    "Filmowe lato: Toy Story 5"                              -> "Toy Story 5",
    "Wakacje w Kinie Orzeł: Drzewo magii"                    -> "Drzewo magii",
    "Wakacje w kinie: Chłopiec na krańcach świata"           -> "Chłopiec na krańcach świata",
    // Thirteenth-wave (2026-06-25) containment-audit strips: decoration wrapping a
    // rated film that no rule caught.
    "26 FFS Być kochaną"                                     -> "Być kochaną",
    "Toy Story 5 2D DUB. SPS"                                -> "Toy Story 5",
    "Vaiana 2D DUB. SPS"                                     -> "Vaiana",
    "Premiera: Kumotry"                                      -> "Kumotry",
    "Premiera!!! Straszny film"                              -> "Straszny film",
    "Dialog przez Film: Co do... Kury?"                      -> "Co do... Kury?",
    "Mistrzowska Kreska: Podwójne życie Weroniki"            -> "Podwójne życie Weroniki",
    "Najlepsze z Najgorszych - Big Shark"                    -> "Big Shark",
    "Brudny Henryk | Najlepsze z Najgorszych"                -> "Brudny Henryk",
    // Kinoteka appends a '[seans bez reklam]' no-ads tag after the banner; the
    // suffix rule must still fire with it present (Multikino Stary Browar
    // duplicate class, 2026-08-28 — the resolved sibling never saw this row).
    "Kupiłem motocykl, który jest wampirem | Najlepsze z Najgorszych [seans bez reklam]" -> "Kupiłem motocykl, który jest wampirem",
    "PIANISTKA | Kino dyskomfortu [seans bez reklam]"        -> "PIANISTKA",
    "KIEŁ | Kino dyskomfortu [seans bez reklam]"             -> "KIEŁ",
    "Sztuka na ekranie - Caravaggio. Arcydzieła niepokornego geniusza" -> "Caravaggio. Arcydzieła niepokornego geniusza",
    "Exhibition On Screen: David Hockney. Pejzaże, portrety i martwe natury" -> "David Hockney. Pejzaże, portrety i martwe natury",
    "Minionki i straszydła - Poranki dziecięce"              -> "Minionki i straszydła",
    // Fourteenth-wave (2026-06-25) programme-cycle prefixes from the
    // resolve-by-synopsis report (each stripped query verified on TMDB).
    "Kinowy Poranek: Lato, kiedy nauczyłam się latać"        -> "Lato, kiedy nauczyłam się latać",
    "Przybliżenia - okiem psychoanalizy: Perfect days"       -> "Perfect days",
    "Kino bez barier dla dzieci: Oskar, Patka i Złoto Bałtyku" -> "Oskar, Patka i Złoto Bałtyku",
    // Fifteenth-wave (2026-06-29) generic cycle/festival banners — colon prefixes
    // and the keyword-guarded pipe suffix.
    // The task's flagship pipe-SUFFIX example (also covered by the named Konwicki
    // rule + the new generic pipe rule); the Polish „…” quotes fold to ASCII.
    "Lawa - opowieść o \"Dziadach\" | Poniedziałki z Konwickim: pisarz – scenarzysta – reżyser" -> "Lawa - opowieść o \"Dziadach\"",
    // The new Konwicki PREFIX form (the existing rule only caught the pipe suffix).
    "Poniedziałki z Konwickim: Lawa"                        -> "Lawa",
    "Poniedziałki z Konwickim: Dolina Issy"                -> "Dolina Issy",
    "Klasyka w kinie: Casablanca"                          -> "Casablanca",
    "Cykl Filmowy: Stalker"                                -> "Stalker",
    "Przegląd Kina Hiszpańskiego: Volver"                  -> "Volver",
    "Filmowe Lato w Kinie: Amelia"                         -> "Amelia",
    "Wakacje z klasyką: Rejs"                              -> "Rejs",
    "Wakacje z klasyką kina: Rejs"                         -> "Rejs",
    // 2026-09-05 audit of the 261 UNRESOLVED PL rows. Two title-case cycle
    // banners the seed misses, both verified against TMDB after the strip:
    // 8 of the 12 Akademia films resolve (Człowiek z żelaza 225, Dzieje grzechu
    // 156627, Fucha 42134, Krzyżacy 66030, Pałac 439339, Potop 36627, Psy 18575,
    // Sala samobójców 72478) and all 3 of the 50 na 51 films do.
    "Akademia Kina Polskiego: Psy (1992)"                  -> "Psy (1992)",
    "Akademia Kina Polskiego: Krzyżacy (1960)"             -> "Krzyżacy (1960)",
    "50 na 51: darmozjad polski"                           -> "darmozjad polski",
    "50 na 51: spis cudzołożnic"                           -> "spis cudzołożnic",
    // The generic keyword-guarded pipe SUFFIX (banner follows the pipe).
    "Persona | Cykl Bergmana"                              -> "Persona",
    "Stalker | Przegląd Tarkowskiego"                      -> "Stalker",
    // 2026-09-05 audit of the PL corpus: 56 films were known ONLY by a
    // pipe-suffixed strand title and 32 of them (57%, against a ~26% corpus
    // baseline) had no TMDB id, because the strand went into the search query.
    // These are the strands by film count, none of which was a recognised
    // keyword — "Młode Horyzonty" alone carried 52 of them.
    "Billy Elliot | Młode Horyzonty"                       -> "Billy Elliot",
    "Dancing Queen | Młode Horyzonty"                      -> "Dancing Queen",
    "Persona | Kinoteka jest Kobietą. W blasku musicali"   -> "Persona",
    "Rejs | TYLKO SZTUKA CIĘ NIE OSZUKA"                   -> "Rejs",
    "Stalker | 10/10 Klasyka filmowa"                      -> "Stalker",
    "Casablanca | POKAZ PRZEDPREMIEROWY"                   -> "Casablanca",
    "Amelia | przedpremiera"                               -> "Amelia",
    "Volver | Kino przy herbatce"                          -> "Volver",
    "Rejs | Kino dyskomfortu"                              -> "Rejs",
    "Persona | Filmowy Wałbrzych"                          -> "Persona",
    "Stalker | KLASYCZNE ŚRODY"                            -> "Stalker",
    "Volver | FKS"                                         -> "Volver",
    "Amelia | EKO-KINO"                                    -> "Amelia",
    // Sixteenth-wave (2026-07-06) TMDB-no-match audit: the '(YYYY) 4K' restoration tag.
    "Generał (1926) 4K"                                    -> "Generał (1926)",
    // a screen-and-language version (UK Savoy Grantham) and Spain's original-version mark (Cine Imf Ondara), recording 38713274617
    "Ramayana: Rise of a Legend 2D - Hindi"                -> "Ramayana: Rise of a Legend",
    "El Elixir De Amor - ÓPERA PREG. MET CAN 18-19 VOSE"   -> "El Elixir De Amor - ÓPERA PREG. MET CAN 18-19",
    "Ghost in the shell (1995) 4K"                         -> "Ghost in the shell (1995)",
    // Eighteenth-wave (2026-07-09) TMDB-no-match audit: English-subtitled-screening
    // marker (dash + bracketed shapes, 'eng' abbreviation). Query-only strip — the
    // EN-subtitle screening keeps its own row (like the Ukrainian version markers) but
    // resolves the base film (Sakr w Canaria → TMDB 1358036, Fatherland → 1437696).
    "Sakr w Canaria - english subtitles"                   -> "Sakr w Canaria",
    "Fatherland (Ojczyzna) [eng subtitles only]"           -> "Fatherland (Ojczyzna)",
    "Perfect Days [english subtitles]"                     -> "Perfect Days",
    // Kino TOMI (Bielsk Podlaski, 2026-09 capture): its ladies' strand under the
    // venue's own name, and the Polish spelling of the EN-subtitle marker.
    "TOMI dla Kobiet - Lalka"                              -> "Lalka",
    "Lalka (z angielskimi napisami)"                       -> "Lalka",
    // Twenty-first wave (2026-08-23), from the convergence leg's TMDB-no-match list.
    // 'Absolwent - odrestaurowana wersja 4K' needs BOTH the 4K rule and the
    // adjective-first restoration rule; the pair is what takes it to a bare film.
    "Absolwent - odrestaurowana wersja 4K"                 -> "Absolwent",
    "Rejs - zremasterowana wersja"                         -> "Rejs",
    "Andy Warhol. Amerykański sen (napisy Pl)"             -> "Andy Warhol. Amerykański sen",
    "Ojczyzna (napisy PL)"                                 -> "Ojczyzna",
    "Ojczyzna (dubbing)"                                   -> "Ojczyzna",
    "Auta (re-release)"                                    -> "Auta",
    // Twenty-second wave (2026-08-28) corpus-wide TMDB-no-match audit — live
    // duplicates confirmed on prod (see ExtraTitleRules.scala for the full note).
    "GŁM:ODZYSKANY:MARCIN KWAŚNY"                          -> "ODZYSKANY",
    "Opętanie - PLAKATOWA TRASA"                           -> "Opętanie",
    "SZTUKA NA EKRANIE - André Rieu Niech żyje Maastricht! (koncert z 2026)" -> "André Rieu Niech żyje Maastricht!",
    "Mistyczka PRZEDPREMIERA"                              -> "Mistyczka",
    "Kino dla Ducha… MISTYCZKA"                            -> "MISTYCZKA",
    "Ghost in the Shell | KLASYCZNE ŚRODY"                 -> "Ghost in the Shell",
    "SMOK (Spotkania Młodych Odkrywców Kina): Przekleństwa niewinności (4K)" -> "Przekleństwa niewinności",
    "Klasyka na TOPie: Do utraty tchu (4K)"                -> "Do utraty tchu",
    "Wymiary Kina na Placu Wilsona: Miłość, śmierć i dojrzewanie w Camp Miasma" -> "Miłość, śmierć i dojrzewanie w Camp Miasma",
    "Wymiary Kina na Starym Rynku: Miłość, śmierć i dojrzewanie w Camp Miasma" -> "Miłość, śmierć i dojrzewanie w Camp Miasma",
    // Twenty-third wave, continued: the banner comes FIRST and the film is QUOTED after
    // it with no colon between, so no colon-anchored prefix rule reaches it and no pure
    // strip can isolate a film that is wrapped rather than prefixed. The left curly “
    // arrives verbatim — the seed quote rules fold „ and ” only.
    "WAKACYJNE PORANKI FILMOWE “JUTRO BĘDĘ ODWAŻNY”"       -> "JUTRO BĘDĘ ODWAŻNY",
    "WAKACYJNE PORANKI FILMOWE “MISS MOXY.KOCIA EKIPA”"    -> "MISS MOXY.KOCIA EKIPA",
    "WAKACYJNE PORANKI FILMWE “PSOTY”"                     -> "PSOTY",
    // Twenty-fifth wave (2026-09-14): Alamo Drafthouse restoration-print suffixes
    // behind the new 'TERROR TUESDAY:' prefix — two words ('4K RESTORATION') or a
    // named format ('ON 35MM'), neither reached by the seed or xtra-4k-suffix
    // (which only matches a bare trailing '4K' / '(4K)').
    "CEMETERY MAN - 4K RESTORATION"                        -> "CEMETERY MAN",
    "THE EXORCIST - ON 35MM"                                -> "THE EXORCIST",
    // Kino Gwiazda (Kętrzyn) glues its senior strand onto the film as a quoted
    // label plus a descriptor tail. The screening keeps its own card (a senior
    // programme is a distinct-audience edition); the query must be the bare film.
    "ELEONORA WSPANIAŁA - \"SENIOR W KINIE\" Cykl filmowy dla widzów 60+" -> "ELEONORA WSPANIAŁA",
    "Eleonora Wspaniała - „Senior w kinie”"                -> "Eleonora Wspaniała",
    "Eleonora Wspaniała – Senior w kinie"                  -> "Eleonora Wspaniała",
    // …and its connoisseur strand, which only Helios's per-cinema tag stripped.
    "GORZKIE ŚWIĘTA - KINO KONESERA"                       -> "GORZKIE ŚWIĘTA",
    // Kino w Kadrze glues its strand AFTER the film with a colon (the film is
    // the colon's left side), and Wielicka Mediateka its release night before it.
    "Chłopiec na krańcach świata: 14 Festiwal Kultury bez Barier. Kino dostępne w Kadrze" -> "Chłopiec na krańcach świata",
    "Ojczyzna: 14 Festiwal Kultury bez Barier. Oscarowe Kino dostępne w Kadrze (16+)"   -> "Ojczyzna",
    "Obcy: Kino Kadr (15+)"                                -> "Obcy",
    "Lalka: Premiera w Kadrze"                             -> "Lalka",
    // …and the same strands under any other venue's name: the rules name no venue.
    "Chłopiec na krańcach świata: Kino dostępne w Muzie"   -> "Chłopiec na krańcach świata",
    "Obcy: Kino Muza (15+)"                                -> "Obcy",
    "Lalka: Premiera w Muzie"                              -> "Lalka",
    "Obcy: Kadr Non-Fiction (16+)"                         -> "Obcy",
    "Obcy: Muza Non-Fiction (16+)"                         -> "Obcy",
    "Oficjalna premiera: Lalka"                            -> "Lalka",
    // Kino Fenix: separator-less Wajda banner, the film's year bare at the end.
    "Wajda Re wizje Kronika wypadków miłosnych 1985"       -> "Kronika wypadków miłosnych (1985)"
  )

  // The strands billed under any venue's name read the venue as a capitalised word. Under the rules' (?i) a bare
  // \p{Lu} matched lower case too, so any word passed for the venue and "Film: kino moralne" was searched as "Film".
  "A strand billed under any venue's name" should "take only a capitalised word for the venue" in {
    thePoint {
      Seq(
        "Film: kino moralne", "Film: premiera w czwartek", "Lalka: kino dostępne w czwartek", "Obcy: kadr non-fiction",
        "naprawdę Junior: Toy Story 5", "Filmoterapia w domu | Drugie życie", "Klasyka w domu: Casablanca",
        "Wymiary Kina na ekranie: Casablanca", "Erupcja | kino dla rodziców", "LATO w domu | Drzewo magii",
        "DZIEŃ DZIECKA w domu - Drzewo magii", "Kobiece Wieczory w Kino domowe: Zupa nic"
      ).foreach(t => withClue(s"search('$t'): ")(withExtras.search(t) shouldBe t))
      // …and still the venue's name, in any case it is billed in.
      withExtras.search("Lalka: Kino Kadr") shouldBe "Lalka"
      withExtras.search("KADR JUNIOR: Toy Story 5") shouldBe "Toy Story 5"
      withExtras.search("LATO w LUNIE | Drzewo magii") shouldBe "Drzewo magii"
    }
  }

  "ExtraTitleRules search strips" should "strip the marker for the external-API query" in {
    thePoint {
      searchStripCases.foreach { case (in, query) =>
        withClue(s"search('$in'): ")(withExtras.query(in) shouldBe query)
      }
    }
  }

  it should "be load-bearing — the seed rules alone leave the marker in place" in {
    thePoint {
      searchStripCases.foreach { case (in, _) =>
        withClue(s"seedOnly.search('$in') should be unchanged: ")(seedOnly.search(in) shouldBe in)
      }
    }
  }

  it should "name no one venue's strand: Helios's own tag is its per-cinema rule's, and the identity model's learned decorations" in {
    // "w Helios RePlay" is peeled by Helios's own rules at ingest and learned as a suffix decoration
    // (identity-decorations.json) by the identity model; a global strip of it named one chain
    thePoint {
      withExtras.search("Wejście smoka w Helios RePlay") shouldBe "Wejście smoka w Helios RePlay"
    }
  }

  it should "strip a '- seans' suffix only when the dash is spaced, never a hyphenated compound" in {
    thePoint {
      Seq("Anty-seans", "Seansowo", "Film o seansach").foreach { title =>
        withClue(s"search('$title'): ")(withExtras.search(title) shouldBe title)
      }
    }
  }

  it should "not fire the quoted-banner rules without their anchor" in {
    // (a) needs a leading quote + a dash; a plain '- subtitle' must survive.
    thePoint {
      withClue("plain dash subtitle: ")(withExtras.search("Rambo - Pierwsza krew") shouldBe "Rambo - Pierwsza krew")
      // A fully-quoted title (no dash, no descriptor tail) hits neither banner rule,
      // so it's left exactly as-is — crucially NOT stripped to empty.
      withClue("fully-quoted, no dash: ")(withExtras.search("\"Whiplash\"") shouldBe "\"Whiplash\"")
      // (b) needs the literal 'w ramach cyklu'; a quoted film with an unrelated 'w …'
      // must NOT be amputated to its first word (left untouched, quotes and all).
      withClue("quoted film, unrelated 'w …': ")(withExtras.search("\"Lato w mieście\"") shouldBe "\"Lato w mieście\"")
    }
  }

  it should "keep a numbered prefix that is not a festival edition, and a nested strand" in {
    // The rule is anchored on the literal word Festiwal/Festival, not on "digits then a
    // colon" — an ordinal in front of an ordinary decorated title must survive it.
    thePoint {
      withClue("numbered non-festival: ")(
        withExtras.search("60. ROCZNICA PREMIERY: Rocznica") shouldBe "60. ROCZNICA PREMIERY: Rocznica")
      // The `{{NSEP}}` name guard stops at the first hard separator, so a strand NESTED
      // under the festival banner keeps its own prefix rather than being peeled a second
      // time — an unnamed 'Word: ' strip is the shape the programme-prefix audit warns
      // about, and 'Klasyka Gatunku' is not a rule.
      withClue("nested strand: ")(
        withExtras.search("12. Przeźrocza Festiwal Filmowy: Klasyka Gatunku: \"Człowiek z żelaza\"") shouldBe
          "Klasyka Gatunku: \"Człowiek z żelaza\"")
    }
  }

  it should "not mistake a film's own parenthetical or restoration wording for decoration" in {
    // The paren tag rule is anchored on the language words themselves, so an ordinary
    // parenthetical disambiguator survives.
    thePoint {
      withClue("real parenthetical: ")(
        withExtras.search("Fatherland (Ojczyzna)") shouldBe "Fatherland (Ojczyzna)")
      // 'Wersja' as part of a TITLE, with no separator in front of it, is not a suffix.
      withClue("wersja in the title: ")(
        withExtras.search("Wersja odrestaurowana mojego życia") shouldBe "Wersja odrestaurowana mojego życia")
    }
  }

  it should "strip a pipe banner only when a cycle keyword follows the pipe" in {
    // 'Banner | Film' shape: a real film (no cycle keyword) after the pipe is KEPT —
    // the keyword guard is what stops the generic pipe rule from amputating the film.
    thePoint {
      withClue("film after pipe kept: ")(
        withExtras.search("Wieczory na tarasie | Persona") shouldBe "Wieczory na tarasie | Persona")
      // The real corpus 'Banner | Film' inverse shapes stay intact (handled as PREFIXES,
      // never eaten as a suffix): the segment after the pipe is the film, not a banner.
      withClue("KINO SENIORA prefix-extracted, not amputated: ")(
        withExtras.query("KINO SENIORA | Ojczyzna") shouldBe "Ojczyzna")
      withClue("LATO w LUNIE prefix-extracted, not amputated: ")(
        withExtras.search("LATO w LUNIE | Drzewo magii") shouldBe "Drzewo magii")
      // And it DOES fire when a cycle word is the first token after the pipe.
      withClue("cycle suffix stripped: ")(
        withExtras.search("Persona | Cykl Bergmana") shouldBe "Persona")
      // The guard still holds against the 2026-09 strand keywords. Kino Nowe
      // Horyzonty publishes BOTH shapes, and the same corpus that supplied
      // "<film> | Młode Horyzonty" also supplies a Fellini banner whose FILM
      // follows the pipe — "GŁOS Z KSIĘŻYCA" is La voce della luna, not a strand.
      withClue("film after pipe still kept alongside the new keywords: ")(
        withExtras.search("FEDERICO FELLINI: ciao a tutti! | GŁOS Z KSIĘŻYCA")
          should endWith ("GŁOS Z KSIĘŻYCA"))
    }
  }

  // Real corpus strings the SEED already partially strips (so they can't go in the
  // load-bearing searchStripCases), proving the eighth-wave suffix still resolves the
  // bare film end-to-end once the seed's '+ …' PlusSuffix has run.
  it should "combine the Alamo Drafthouse SPECIAL EVENT prefix with the seed anniversary suffix" in {
    // Every SPECIAL EVENT row in the corpus carries a trailing 'Nth ANNIVERSARY',
    // which the SEED's own 'structural-anniversary-suffix' already strips — so this
    // can't go in the load-bearing programmeCases list above (seedOnly.search would
    // NOT be unchanged). The prefix rule + that seed rule together take it to the
    // bare film.
    thePoint {
      withClue("programmePrefix: ")(
        withExtras.programmePrefix("SPECIAL EVENT: A BEAUTIFUL MIND - 25TH ANNIVERSARY") shouldBe Some("SPECIAL EVENT: "))
      withClue("search: ")(
        withExtras.search("SPECIAL EVENT: A BEAUTIFUL MIND - 25TH ANNIVERSARY") shouldBe "A BEAUTIFUL MIND")
      withClue("search: ")(
        withExtras.search("SPECIAL EVENT: IT'S A WONDERFUL LIFE - 80TH ANNIVERSARY") shouldBe "IT'S A WONDERFUL LIFE")
      withClue("search: ")(
        withExtras.search("SPECIAL EVENT: THE MALTESE FALCON (1941) - 85TH ANNIVERSARY") shouldBe "THE MALTESE FALCON (1941)")
    }
  }

  it should "resolve banner suffixes that sit behind a seed-stripped '+ …' tail" in {
    thePoint {
      withClue("Lato + Modowy tail: ")(
        withExtras.search("Klatka dla ptaków | Lato z Robinem Williamsem + Modowy Klub Filmowy") shouldBe "Klatka dla ptaków")
      // Ninth-wave: the 'Filmoterapia w Lunie' series pipe-wraps the film in the
      // middle; the seed's '+ …' PlusSuffix already drops '+ rozmowa Martyny Harland',
      // so this can't go in the load-bearing list. The xtra rule captures the middle
      // segment regardless of the tail.
      withClue("Filmoterapia w Lunie pipe-wrapped: ")(
        withExtras.search("Filmoterapia W Lunie | O czym sobie nie mówmy | seans + rozmowa Martyny Harland") shouldBe "O czym sobie nie mówmy")
      withClue("Filmoterapia w Lunie no tail: ")(
        withExtras.search("Filmoterapia w Lunie | Drugie życie") shouldBe "Drugie życie")
      withClue("Filmoterapia under another venue's name: ")(
        withExtras.search("Filmoterapia w Muzie | Drugie życie | seans + rozmowa") shouldBe "Drugie życie")
      withClue("seed alone leaves the other venue's Filmoterapia: ")(
        seedOnly.search("Filmoterapia w Muzie | Drugie życie | seans + rozmowa") should startWith("Filmoterapia w Muzie |"))
    }
  }

  // ── negative controls: real titles must survive untouched ──────────────────

  private val untouched = Seq(
    "Top Gun: Maverick",
    "Mufasa: Król Lew",
    "Diabeł ubiera się u Prady 2",
    "Ojczyzna",
    "2001: Odyseja kosmiczna",
    "Trzy kolory: Czerwony",
    "Rambo: Pierwsza krew",
    // The 'pokaz' suffix must not amputate a real '- Seans …' subtitle.
    "Pan Li - Seans Spirytustyczny",
    // The full-length-competition strip must NOT touch the short-film SETS (they
    // don't decode to a single film, so stripping the banner is pointless): the
    // rule requires PEŁNOMETRAŻOWYCH + a dash, not KRÓTKOMETRAŻOWYCH + a colon.
    "Międzynarodowy Konkurs Filmów Krótkometrażowych: set II – MOST",
    // The capital-'I' format wrapper is case-SENSITIVE on the 'I' so the Polish
    // conjunction ' i ' (and the lowercase title) can't trigger it.
    "Lilo i Stitch",
    "Asterix i Obelix: Imperium smoka",
    // The dot-'Spotkanie' suffix needs a PERIOD before 'spotkani…'; a title that
    // merely CONTAINS 'spotkania' must survive (no period, no following ' z').
    "Bliskie spotkania trzeciego stopnia",
    // Thirteenth-wave containment traps: a rated film appears as a BARE substring
    // here, but the surrounding text is NOT a strippable banner — the strips must
    // be anchored, never blind contains. These must survive whole.
    "Minimaraton Supergirl & Superman",   // a double-feature bundle, NOT 'Supergirl'
    "Szlagierowy zawrót głowy",            // ⊅ 'Zawrót głowy' (Vertigo) — ordinary words
    // 'po śląsku' is part of the release's own title, not a strippable dub suffix —
    // a twelfth-wave rule that stripped it was dropped; this guards against re-adding.
    "Seksmisja po śląsku",
    // Seventeenth-wave prefixes are specific banners, not bare words: a bare
    // 'Replika' and the bare director name 'Radu Jude' (the cycle needs the literal
    // '. Retrospektywa:' / 'KFF:'/'Młodzi i Film:' tail) must survive untouched.
    "Replika",
    "Radu Jude",
    // The English-subtitles suffix needs the literal 'subtitles' keyword at the end
    // after a separator — a real title merely CONTAINING 'English' must survive.
    "The English Patient",
    "An Englishman in New York"
  )

  it should "never touch a plain colon/word title" in {
    thePoint {
      untouched.foreach { t =>
        withClue(s"search('$t'): ")(withExtras.search(t) shouldBe t)
        withClue(s"structural('$t'): ")(withExtras.structural(t) shouldBe t)
        withClue(s"programmePrefix('$t'): ")(withExtras.programmePrefix(t) shouldBe None)
      }
    }
  }

  // ── canonical merges: spelling variants collapse to ONE sanitize key ────────
  // `mergeKey` reproduces `TitleNormalizer.sanitize` exactly (deburr ∘ canonical ∘
  // normalize, lower-cased + alphanumeric-only) — the `_id`-keying that decides
  // whether two listings fold into the same `movies` row. Two variants sharing a
  // key merge; the staging newcomer check (`MovieCache`) recognises an already-known
  // film by that same key, so an unmerged spelling re-incubates ("appears and
  // disappears" in /debug staging). These are the real "Mandalorian i Grogu" corpus
  // spellings (common/.../prod-movies/titles.txt), all keyed to the canonical film.

  private def mergeKey(rs: TitleRuleSet, t: String): String =
    tools.TextNormalization.deburr(rs.canonical(normalize(t)))
      .toLowerCase(Locale.ROOT).replaceAll("[^\\p{L}\\p{N}]+", "")

  // The merge key a scraped title actually lands on: format/version tags are
  // peeled by the shared `FormatTags` at ingest (MovieCache.recordCinemaScrape)
  // BEFORE the title is keyed, so a fold check must strip first. (Spelling/prefix
  // variants carry no format tag → extractFormatTags is a no-op for them.)
  private def foldKey(rs: TitleRuleSet, t: String): String =
    mergeKey(rs, services.titles.FormatTags.extractFormatTags(t)._1)

  private val canonicalFilm = "Mandalorian i Grogu"

  // Variants that the SEED alone already merges (the capitalised franchise prefix,
  // the ' & ' → ' i ' unification) — a baseline so the load-bearing split below is
  // honest about which spellings only the additions rescue.
  private val seedAlreadyMerges = Seq(
    "Gwiezdne Wojny: Mandalorian i Grogu",
    "Mandalorian & Grogu"
  )

  // Variants ONLY the additions merge — the lower-case prefix, the trailing
  // language/format suffixes, the parenthesised sound tag, the English title.
  private val additionsMerge = Seq(
    "Gwiezdne wojny: Mandalorian i Grogu",
    "Gwiezdne wojny: mandalorian i grogu",
    "GWIEZDNE WOJNY: MANDALORIAN i GROGU",
    "Gwiezdne wojny: mandalorian & grogu",
    "Gwiezdne wojny: Mandalorian i Grogu (Dolby Atmos)",
    "Gwiezdne wojny: Mandalorian i Grogu 2D DUBBING",
    "Gwiezdne wojny: Mandalorian i Grogu 2D NAPISY",
    "Mandalorian & Grogu - 2D DUB",
    "Mandalorian i Grogu [napisy]",
    "Mandalorian i Grogu/dubbing",
    "Mandalorian i Grogu/napisy",
    "The Mandalorian and Grogu 2D DUB",
    "The Mandalorian and Grogu 2D NAP"
  )

  private val canonicalKey = mergeKey(seedOnly, canonicalFilm) // "mandalorianigrogu"

  "ExtraTitleRules canonical merges" should "fold every Mandalorian i Grogu spelling onto one key" in {
    thePoint {
      (seedAlreadyMerges ++ additionsMerge).foreach { v =>
        withClue(s"foldKey('$v'): ")(foldKey(withExtras, v) shouldBe canonicalKey)
      }
    }
  }

  it should "be load-bearing — the seed rules leave the addition-only spellings unmerged" in {
    thePoint {
      additionsMerge.foreach { v =>
        withClue(s"seedOnly.mergeKey('$v') should NOT yet equal the film key: ")(
          mergeKey(seedOnly, v) should not be canonicalKey)
      }
    }
  }

  it should "strip trailing language/format suffixes across films (not just M&G)" in {
    val cases = Seq(
      "Toy Story 5 2D DUBBING"        -> "Toy Story 5",
      "Straszny film napisy"          -> "Straszny film",
      "Supergirl/dubbing"             -> "Supergirl",
      "Ojczyzna / napisy"             -> "Ojczyzna",
      "Hopnięci | DUBBING"            -> "Hopnięci",
      "Wielkie piękno – napisy"       -> "Wielkie piękno",
      "Drzewo magii 2D DUBBING"       -> "Drzewo magii",
      "Babystar - lektor"             -> "Babystar"
    )
    thePoint {
      cases.foreach { case (variant, base) =>
        withClue(s"foldKey('$variant') vs '$base': ")(
          foldKey(withExtras, variant) shouldBe foldKey(withExtras, base))
      }
    }
  }

  it should "merge parenthesised format / 'wersja oryginalna' / 'ORG' / parenthesised-year variants onto the base" in {
    val cases = Seq(
      "Toy Story 5 (Dubbing PL)"        -> "Toy Story 5",
      "Toy Story 5 [dubbing PL]"        -> "Toy Story 5",
      "Toy Story 5 (Napisy PL)"         -> "Toy Story 5",
      "Toy Story 5 - wersja oryginalna" -> "Toy Story 5",
      "Toy Story 5 - ORG"               -> "Toy Story 5",
      "500 mil (lektor)"                -> "500 mil",
      "Milczenie owiec (1991)"          -> "Milczenie owiec",
      "Mikey i Nicky (1976)"            -> "Mikey i Nicky",
      // Every DELIMITED year shape `EmbeddedYear` reads is also stripped from the
      // merge key: square / curly / angle brackets, and a separator-prefixed year.
      "Milczenie owiec [1991]"          -> "Milczenie owiec",
      "Osiem i pół {1963}"              -> "Osiem i pół",
      "Lawa <1989>"                     -> "Lawa",
      "Pan Tadeusz - 1999"              -> "Pan Tadeusz",
      "Pan Tadeusz, 1999"               -> "Pan Tadeusz"
    )
    thePoint {
      cases.foreach { case (variant, base) =>
        withClue(s"foldKey('$variant') vs '$base': ")(
          foldKey(withExtras, variant) shouldBe foldKey(withExtras, base))
      }
    }
  }

  it should "be load-bearing — the seed rules leave the paren/curly/angle/separator year spellings unmerged" in {
    // The seed has no GLOBAL year strip (its `kinematograf-year` is PerCinema), so
    // the paren, curly, angle and separator forms merge only WITH the extras.
    // (Square `[1991]` is NOT here: the seed's trailing-`[…]` format-tag strip
    // already folds it, so it isn't addition-only.)
    thePoint {
      Seq(
        "Milczenie owiec (1991)" -> "Milczenie owiec",
        "Osiem i pół {1963}"     -> "Osiem i pół",
        "Lawa <1989>"            -> "Lawa",
        "Pan Tadeusz - 1999"     -> "Pan Tadeusz",
        "Pan Tadeusz, 1999"      -> "Pan Tadeusz"
      ).foreach { case (variant, base) =>
        withClue(s"seedOnly.foldKey('$variant') should NOT yet equal '$base': ")(
          foldKey(seedOnly, variant) should not be foldKey(seedOnly, base))
      }
    }
  }

  // The '– Premiera' release-announcement suffix is stripped for the LOOKUP only (since 2026-10-01): a
  // premiere screening keeps its own title and row, as a przedpremiera does. Every separator/case/qualifier shape.
  it should "look the film up without the '– Premiera' suffix, keeping the premiere its own row" in {
    val cases = Seq(
      "Zbrodnie przyszłości – Premiera", "Zbrodnie przyszłości - Premiera", "Zbrodnie przyszłości — PREMIERA",
      "Zbrodnie przyszłości | Premiera", "Zbrodnie przyszłości: premiera", "Zbrodnie przyszłości – Wielka Premiera",
      "Zbrodnie przyszłości | Polska premiera", "Zbrodnie przyszłości - śląska premiera", "Zbrodnie przyszłości – premiera filmu",
      // Qualifier AFTER 'Premiera' (national/world premiere), not just before it.
      "Zbrodnie przyszłości - Premiera Krajowa", "Zbrodnie przyszłości | Premiera Ogólnopolska", "Zbrodnie przyszłości – premiera światowa")
    thePoint {
      cases.foreach { variant =>
        withClue(s"apiQuery('$variant'): ")(withExtras.search(variant) shouldBe "Zbrodnie przyszłości")
        withClue(s"canonical('$variant') keeps it: ")(withExtras.canonical(variant) shouldBe variant)
        withClue(s"foldKey('$variant') stays its own: ")(foldKey(withExtras, variant) should not be foldKey(withExtras, "Zbrodnie przyszłości"))
      }
    }
  }

  it should "be load-bearing — the seed rules search the '– Premiera' suffix along" in {
    thePoint {
      seedOnly.search("Zbrodnie przyszłości – Wielka Premiera") should not be "Zbrodnie przyszłości"
    }
  }

  it should "not strip a bare 'Premiera' / 'przedpremiera' — no separator, or the przed- prefix" in {
    val unharmed = Seq(
      "Premiera",                          // the bare word IS the title — no separator
      "Ostatnia Premiera",                 // space-joined, not a banner separator
      "Takie jest życie - przedpremiera",  // an EARLIER screening — kept its own row (query-only strip)
      "Ojczyzna | przedpremierowo"
    )
    thePoint {
      unharmed.foreach { t =>
        withClue(s"canonical('$t') unchanged: ")(withExtras.canonical(t) shouldBe t)
      }
    }
  }

  // The anniversary re-release suffix. Both existing rules for it are
  // GlobalStructural — they shape the TMDB query but leave the decoration in the
  // DISPLAY title and the merge key, so kinowo.net served
  // /poznan/film/terminator-2-dzien-sadu-35-rocznica as its own card beside the
  // base film. A round-anniversary re-release IS the film, so the canonical rule
  // folds it. Every case below is a real prod spelling
  // (common/.../prod-movies/titles.txt) except the Terminator one, which is the
  // live row that prompted the rule.
  it should "strip the 'N. Rocznica' suffix from the display title and fold onto the base film" in {
    val cases = Seq(
      "Terminator 2: dzień sądu - 35. Rocznica"                    -> "Terminator 2: dzień sądu",
      "Terminator 2: dzień sądu – 35. rocznica"                    -> "Terminator 2: dzień sądu",
      "Terminator 2: dzień sądu | 35 Rocznica"                     -> "Terminator 2: dzień sądu",
      // No separator at all — the number follows the title on a bare space.
      "Kosmiczny Mecz 30. Rocznica"                                -> "Kosmiczny Mecz",
      // '.' separator, and no dot after the number.
      "Kosmiczny mecz. 30 rocznica"                                -> "Kosmiczny mecz",
      // Qualifier words after 'rocznica' — the tail the seed rule's `$` anchor
      // right after 'rocznica' could never reach.
      "Faraon – jerzy kawalerowicz – 60. Rocznica premiery"        -> "Faraon – jerzy kawalerowicz",
      "Ostatni dzień lata – tadeusz konwicki / 100. Rocznica urodzin" -> "Ostatni dzień lata – tadeusz konwicki",
      "Salto | 100. rocznica urodzin Tadeusza Konwickiego"         -> "Salto",
      "Matka Joanna od Aniołów | 100. rocznica urodzin Konwickiego" -> "Matka Joanna od Aniołów"
    )
    thePoint {
      cases.foreach { case (variant, base) =>
        withClue(s"canonical('$variant') → '$base': ")(
          withExtras.canonical(variant) shouldBe base)
        withClue(s"foldKey('$variant') vs '$base': ")(
          foldKey(withExtras, variant) shouldBe foldKey(withExtras, base))
      }
    }
  }

  it should "be load-bearing — the seed rules leave the 'N. Rocznica' suffix on the display title" in {
    thePoint {
      Seq(
        "Terminator 2: dzień sądu - 35. Rocznica",
        "Kosmiczny mecz. 30 rocznica",
        "Salto | 100. rocznica urodzin Tadeusza Konwickiego"
      ).foreach { v =>
        withClue(s"seedOnly.canonical('$v') should still carry the suffix: ")(
          seedOnly.canonical(v) shouldBe v)
      }
    }
  }

  it should "not mistake a retrospective banner or a film named 'Rocznica' for an anniversary suffix" in {
    val unharmed = Seq(
      // The 2025 Polish film literally titled "Rocznica" — no number, no strip.
      "Rocznica",
      // Accusative 'rocznicę': a DIRECTOR retrospective, not this film's own
      // anniversary. A greedy tail here would leave a dangling "… Wajdy w".
      "BRZEZINA | WAJDA: re- wizje. Przegląd filmów Andrzeja Wajdy w 100. rocznicę urodzin",
      "Tadeusz Konwicki w 100. rocznicę urodzin – Jak daleko stąd, jak blisko",
      "Monterey Pop - seans przedpremierowy w rocznicę koncertu",
      // The banner IS the listing — nothing precedes the marker, so stripping it
      // would key the row on an empty title.
      "100. rocznica urodzin Tadeusza Konwickiego: \"Przechodzień\", \"Jak daleko stąd, jak blisko\"",
      "90. rocznica urodzin Pavarottiego- Koncert gwiazd z Arena di Verona Napisy PL"
    )
    thePoint {
      unharmed.foreach { t =>
        withClue(s"canonical('$t') unchanged: ")(withExtras.canonical(t) shouldBe t)
      }
    }
  }

  // ── live-relay broadcasts: one production, one banner spelling ─────────────
  // Every spelling below is a real listing from the recorded fixtures (kinoheld + cineamo for Germany; Flicks,
  // Spektrix, Cineworld, Showcase for the UK; Multikino, Cinema City, Helios, Gdyńskie Centrum Filmowe and
  // prod-movies/titles.txt for Poland; the US hard-cluster corpus). Each group is ONE production its country's
  // venues billed apart — before the rules each spelling keyed, and showed, its own card.
  private def countryRules(c: models.Country) = TitleRuleSet.forCountry(c)
  private def countrySeed(c: models.Country) = TitleRuleSet(TitleRules.all.filter(_.appliesTo(c)))

  private type BroadcastGroup = (models.Country, String, Seq[String])

  private val germanBroadcastGroups: Seq[BroadcastGroup] = {
    import models.Country._
    Seq(
      (Germany, "Royal Ballet & Opera: Romeo und Julia", Seq(
        "RBO 26/27: Romeo und Julia (Royal Ballet) (Aufz.)",
        "RBO 2026/27: Romeo und Julia (The Royal Ballet)",
        "RBO 2026/27: Romeo und Julia (Royal Ballet)")),
      (Germany, "Royal Ballet & Opera: Carmen", Seq(
        "RBO 26/27: Carmen (Royal Opera)",
        "RBO 2026/27: Carmen (The Royal Opera)",
        "RBO Live 2026/27: Carmen (Royal Opera)",
        "Royal Ballet & Opera 2026/27: Carmen")),
      (Germany, "Royal Ballet & Opera: Der Nussknacker", Seq(
        "RBO 26/27: Der Nussknacker (Royal Ballet) (Aufz.)",
        "RBO 2026/27: Der Nussknacker (The Royal Ballet)")),
      (Germany, "National Theatre Live: Audience", Seq(
        "NT Live: Audience",
        "National Theatre Live: Audience"))
    )
  }

  private val britishBroadcastGroups: Seq[BroadcastGroup] = {
    import models.Country._
    Seq(
      (UnitedKingdom, "Royal Ballet & Opera: Swan Lake", Seq(
        "RBO Cinema Season 2026-27: Swan Lake",
        "Royal Ballet & Opera 2026/27: Swan Lake",
        "The Royal Ballet: Swan Lake")),
      (UnitedKingdom, "Royal Ballet & Opera: Tosca", Seq(
        "RBO Cinema Season 2026-27: Tosca",
        "Royal Ballet & Opera -Tosca (2027)",
        "Royal Ballet and Opera: Tosca")),
      (UnitedKingdom, "National Theatre Live: Golden Boy", Seq(
        "NT Live: Golden Boy",
        "NTL: Golden Boy",
        "NTL Live: Golden Boy",
        "National Theatre Live: Golden Boy"))
    )
  }

  private val americanAndPolishBroadcastGroups: Seq[BroadcastGroup] = {
    import models.Country._
    Seq(
      (UnitedStates, "The Metropolitan Opera: Otello", Seq(
        "The Metropolitan Opera 2026/27: Otello",
        "Met Opera 2026-27: Otello",
        "Met Opera: Otello",
        "MET Opera: Otello (2027)",
        "The Metropolitan Opera: Otello (2027)")),
      (Poland, "National Theatre Live: Audiencja", Seq(
        "NT Live: Audiencja",
        "NT Live Audiencja",
        "Audiencja - National Theatre Live 2026",
        "Audiencja | TEATR W KINIE | National Theatre Live")),
      (Poland, "National Theatre Live: Playboy zachodniego świata", Seq(
        "NT Live: Playboy zachodniego świata",
        "Playboy zachodniego świata - National Theatre Live 2026",
        "Playboy zachodniego świata | TEATR W KINIE | National Theatre Live")),
      (Poland, "Royal Ballet & Opera: Manon", Seq(
        "Royal Ballet and Opera Sezon Kinowy 2026-27: Manon",
        "Royal Ballet & Opera 2026/27: Manon")),
      (Poland, "The Metropolitan Opera: Samson i dalila", Seq(
        "Samson i dalila | metropolitan opera: live in hd 2026/27"))
    )
  }

  private val broadcastGroups: Seq[BroadcastGroup] =
    germanBroadcastGroups ++ britishBroadcastGroups ++ americanAndPolishBroadcastGroups

  "the live-relay broadcast rules" should "give every spelling of one production one banner and one key" in {
    thePoint {
      broadcastGroups.foreach { case (country, unified, spellings) =>
        val rules = countryRules(country)
        spellings.foreach { s =>
          withClue(s"[$country] canonical('$s'): ")(rules.canonical(normalize(s)) shouldBe unified)
          withClue(s"[$country] mergeKey('$s'): ")(mergeKey(rules, s) shouldBe mergeKey(rules, unified))
        }
      }
    }
  }

  it should "be load-bearing — the seed rules leave each production split across its spellings" in {
    thePoint {
      broadcastGroups.filter(_._3.size > 1).foreach { case (country, _, spellings) =>
        withClue(s"[$country] seed keys of ${spellings.mkString(" / ")}: ")(
          spellings.map(mergeKey(countrySeed(country), _)).distinct.size should be > 1)
      }
    }
  }

  it should "keep the banner, so a broadcast never folds onto a film of the work's name" in {
    thePoint {
      broadcastGroups.foreach { case (country, unified, _) =>
        val work = unified.substring(unified.indexOf(": ") + 2)
        withClue(s"[$country] '$unified' vs '$work': ")(
          mergeKey(countryRules(country), unified) should not be mergeKey(countryRules(country), work))
      }
    }
  }

  it should "leave alone a banner that IS the listing, and titles that merely mention a house or a season" in {
    thePoint {
      Seq(
        "The Metropolitan Opera 2026-27 Live in HD Series",
        "The Metropolitan Opera 2026-2027 Special Program",
        "Met Opera Live in HD",
        "Royal Ballet & Opera Live",
        "The Royal Ballet",
        "Uwierz w ducha | 10/10 Klasyka filmowa",
        "Katy Perry: The Lifetimes Tour - Live From Paris",
        "September 5 - The Day Terror Went Live",
        "Manon"
      ).foreach { t =>
        withClue(s"canonical('$t') unchanged: ")(countryRules(models.Country.UnitedKingdom).canonical(t) shouldBe t)
      }
    }
  }

  // A screen-format tag glued BETWEEN the film and a premiere marker — the real "ODYSEJA - 2D napisy -
  // Premiera Krajowa" (Kino Hel, Konin): `FormatTags` peels format only from the END, so the premiere strip
  // takes the format with it — for the lookup; the screening keeps its row.
  it should "look the film up without a format tag glued before a premiere marker" in {
    thePoint {
      Seq("ODYSEJA - 2D napisy - Premiera Krajowa" -> "ODYSEJA", "Odyseja - 2D dubbing - Premiera" -> "Odyseja",
        "Toy Story 5 | 3D napisy | Premiera Ogólnopolska" -> "Toy Story 5").foreach { case (variant, base) =>
        withClue(s"apiQuery('$variant'): ")(withExtras.search(variant) shouldBe base)
      }
    }
  }

  // "Niesamowite przygody skarpetek 3. Ale kosmos!" is TMDB-no-match, so nothing
  // folds its fragments — Helios's Roman "III", Cinema City's source-truncated
  // "Ale ko", the subtitle-less "…skarpetek 3", and the format-tagged variants
  // each key separately. The xtra-canonical-skarpetek-3 rule collapses them all.
  private val skarpetek3Variants = Seq(
    "Niesamowite przygody skarpetek 3",
    "Niesamowite przygody skarpetek III",
    "Niesamowite przygody skarpetek 3. Ale ko",          // Cinema City source truncation
    "Niesamowite przygody skarpetek 3. Ale kosmos",
    "Niesamowite przygody skarpetek 3. Ale kosmos!",
    "Niesamowite przygody skarpetek 3. Ale kosmos! 2D Dubbing"
  )
  private val skarpetek3Canonical = "Niesamowite przygody skarpetek 3. Ale kosmos!"

  it should "fold every 'skarpetek 3. Ale kosmos!' spelling onto one key" in {
    val key = mergeKey(withExtras, skarpetek3Canonical)
    thePoint {
      skarpetek3Variants.foreach { v =>
        withClue(s"mergeKey('$v'): ")(mergeKey(withExtras, v) shouldBe key)
      }
    }
  }

  it should "be load-bearing — the seed rules leave the skarpetek-3 truncated/format spellings unmerged" in {
    val key = mergeKey(seedOnly, skarpetek3Canonical)
    // The "Ale ko" Cinema-City truncation and the "2D Dubbing" format-tagged
    // spelling only merge WITH the extras. (The subtitle-less "…skarpetek 3",
    // the Roman "III", and the bare "…Ale kosmos" without the "!" already share
    // the seed key — the alphanumeric-only sanitize drops the trailing "!" — so
    // those are NOT the load-bearing cases.)
    thePoint {
      Seq(
        "Niesamowite przygody skarpetek 3. Ale ko",
        "Niesamowite przygody skarpetek 3. Ale kosmos! 2D Dubbing"
      ).foreach { v =>
        withClue(s"seedOnly.mergeKey('$v') should NOT yet equal the canonical key: ")(
          mergeKey(seedOnly, v) should not be key)
      }
    }
  }

  it should "keep the FIRST and SECOND skarpetek films as their own rows" in {
    val third = mergeKey(withExtras, skarpetek3Canonical)
    thePoint {
      Seq(
        "Niesamowite przygody skarpetek",                  // film 1 — no number
        "Niesamowite przygody skarpetek 2. Skarpetki górą!" // film 2
      ).foreach { v =>
        withClue(s"mergeKey('$v') must NOT collapse into film 3: ")(
          mergeKey(withExtras, v) should not be third)
      }
    }
  }

  // The touring "Federico Fellini: ciao a tutti!" retrospective (Kino Pałacowe,
  // Gdyńskie Centrum Filmowe, Pionier, … ~12 cinemas) brands each film with the
  // banner in many shapes: a "Federico Fellini:" / "Fellini." prefix, an optional
  // "ciao a tutti!" / "Ciao a tutti:" subtitle, and a "| / – przegląd Federico
  // Fellini …" suffix. The GlobalStructural strip already resolves the bare film on
  // TMDB (the searchTitle cases above), but the banner stayed in the MERGE KEY — so
  // the scraped decorated form keyed DIFFERENTLY from the bare TMDB display title
  // and `MovieCache.recordCinemaScrape` re-diverted the row into staging on every
  // 30-min scrape, never settling: Trójmiasto's served-films count flapped ~172↔200
  // (the swing was entirely Gdyńskie Centrum Filmowe). The canonical strip folds
  // every decorated form onto the bare film's key so the row settles.
  private val felliniDecorated = Seq(
    "Federico Fellini: Noce Cabirii"                       -> "Noce Cabirii",
    "Federico fellini: Noce Cabirii"                       -> "Noce Cabirii",
    "Federico Fellini: ciao a tutti! Słodkie życie"        -> "Słodkie życie",
    "FEDERICO FELLINI: ciao a tutti!: Wałkonie"            -> "Wałkonie",
    "Federico Fellini SŁODKIE ŻYCIE"                       -> "Słodkie życie",
    "Fellini. Noce Cabirii"                                -> "Noce Cabirii",
    "Fellini. Ciao a tutti: Wałkonie"                      -> "Wałkonie",
    "Słodkie życie | Federico Fellini: ciao a tutti!"      -> "Słodkie życie",
    "Wałkonie – przegląd FEDERICO FELLINI: ciao a tutti!"  -> "Wałkonie",
    // Suffix banner with the release year glued in BEFORE it ("<film> (1957) |
    // FEDERICO FELLINI …", Kino Roma's exact prod form, incl. a double space). The
    // year-in-title is mid-string while the banner is present, so the banner strip
    // must run BEFORE the trailing-paren-year strip — otherwise the year survives
    // ("nocecabirii1957") and the row never merges with the bare form, re-diverting
    // into staging every tick (ReScrapeIdempotencySpec).
    "Noce Cabirii (1957) | FEDERICO FELLINI: ciao a tutti!" -> "Noce Cabirii",
    "Wałkonie (1953) |  FEDERICO FELLINI: ciao a tutti!"    -> "Wałkonie"
  )

  it should "fold every Fellini-retrospective decoration onto the bare film's merge key (the Trójmiasto/GCF served-count flap)" in {
    thePoint {
      felliniDecorated.foreach { case (decorated, bare) =>
        withClue(s"mergeKey('$decorated') vs '$bare': ")(
          mergeKey(withExtras, decorated) shouldBe mergeKey(withExtras, bare))
      }
    }
  }

  it should "be load-bearing — the seed rules leave the Fellini banner in the key" in {
    thePoint {
      felliniDecorated.foreach { case (decorated, bare) =>
        withClue(s"seedOnly.mergeKey('$decorated') should NOT yet equal '$bare': ")(
          mergeKey(seedOnly, decorated) should not be mergeKey(seedOnly, bare))
      }
    }
  }

  // Ukrainian-language screenings are a DISTINCT version (a separate audience),
  // so the language/format strip must NOT eat a Ukrainian marker — the variant
  // keeps its own key and stays its own row, exactly like a dub/programme
  // edition. Only the Polish format suffixes above (2D DUBBING, /napisy, lektor)
  // fold; "ukraiński/ukrainian <dub|napisy|lektor>" survives untouched.
  it should "keep Ukrainian-language variants as their own row (not fold them into the base)" in {
    val ukrainian = Seq(
      "Dzień objawienia ukraiński dubbing",
      "Mandalorian i Grogu. Ukrainian dubbing",
      "Toy Story 5 ukraiński napisy",
      "Toy Story 5 (ukraiński dubbing)"
    )
    thePoint {
      ukrainian.foreach { v =>
        withClue(s"canonical('$v') must be unchanged (Ukrainian marker preserved): ")(
          withExtras.canonical(v) shouldBe v)
        // And it must NOT collapse onto the base film's key.
        val base = v.replaceAll("(?i)\\s*\\(?\\s*ukrai[ńn]ski|ukrainian.*$", "").trim
        withClue(s"mergeKey('$v') should NOT equal the base '$base': ")(
          mergeKey(withExtras, v) should not be mergeKey(withExtras, base))
      }
    }
  }

  // Negative controls: a real title that merely CONTAINS a digit+D or ends in an
  // unrelated word must not be eaten by the trailing-format / paren-year strips.
  it should "not strip format-shaped fragments from real titles" in {
    val unharmed = Seq(
      "Avatar 3D",            // bare 3D, no dub/napisy word behind it
      "2001: Odyseja kosmiczna",
      "Klub",                 // ends in 'b', must not look like 'dub'
      "Lektor",               // the bare word is a title here, not a suffix
      "1917",                 // a bare year that IS the title — not parenthesised, must survive
      "Blade Runner 2049",    // trailing year, but unparenthesised + part of the title
      "Top Gun: Maverick"
    )
    thePoint {
      unharmed.foreach { t =>
        withClue(s"canonical('$t') unchanged: ")(withExtras.canonical(t) shouldBe t)
      }
    }
  }

  // ── per-cinema (client) rules: venue junk stripped at ingestion ─────────────
  // `perCinema(slug, raw)` is what the owning client now runs in `cinemaClean`.

  private val perCinemaCases = Seq(
    ("kino-bajka",   "TOY STORY 5 2D DUB. SPS")               -> "TOY STORY 5",
    ("kino-bajka",   "VAIANA 2D DUB. SPS")                    -> "VAIANA",
    ("kino-bajka-kluczbork", "KLAPS / Kino Kobiet: Jak żyć, żeby nie zwariować") -> "Kino Kobiet: Jak żyć, żeby nie zwariować",
    ("kino-bajka-kluczbork", "KLAPS / KINO KOBIET: Przepis na święta")           -> "KINO KOBIET: Przepis na święta",
    ("cyfrowe-kino", "Premiera! toy story 5")                 -> "toy story 5",
    ("kino-kijow",   "Diabeł ubiera się u Prady 2 Napisy PL") -> "Diabeł ubiera się u Prady 2",
    ("kino-kijow",   "Mawka: Prawdziwy mit UA Napisy PL")     -> "Mawka: Prawdziwy mit",
    ("kino-kijow",   "On drive UKR NAPISY PL")                -> "On drive",
    // Shared-portal venues (cleaned via Cinema.slug in their owning client).
    ("kino-oskard",     "Following/Kino Cafe")                -> "Following",
    ("kino-oskard",     "Supergirl/dubbing/Kino Cafe")        -> "Supergirl",
    ("kino-na-starowce", "Toy story 5 akcja lato w kinie")    -> "Toy story 5",
    ("kino-na-starowce", "Vaiana - film akcja lato w kinie")  -> "Vaiana",
    ("kino-stary-mlyn", "Toy Story 5 sensoryczny")            -> "Toy Story 5",
    ("kino-farys",      "Tot story 5")                        -> "Toy Story 5"
  )

  /** Two banners that no single tier can strip, pinned end to end.
   *
   *  Neither list above sees the whole path: `programmeCases` folds the structural tier
   *  only, `perCinemaCases` the ingest tier only. These two titles need BOTH, and each
   *  for a reason that would go unnoticed if only the halves were tested — the seed
   *  meeting-cycle rule stops at the first colon and leaves an inner banner behind, and
   *  the seed slash rule would throw the film away entirely if the house brand were not
   *  already gone by the time the structural tier runs. */
  "a banner that takes two tiers to strip" should "still reach the bare film" in {
    thePoint {
      withExtras.search("Spotkania O! złości: czułe kino: W głowie się nie mieści 2") shouldBe
        "W głowie się nie mieści 2"
      withExtras.search(
        withExtras.perCinema(TitleRuleKey("kino-bajka-kluczbork"), "KLAPS / Kino Kobiet: Jak żyć, żeby nie zwariować")) shouldBe
        "Jak żyć, żeby nie zwariować"
    }
  }

  /** Listings of the 2026-10-07 Polish recording whose TMDB query kept a screening marker
   *  (SearchQueryMarkersSpec over the recorded corpus), each through the whole query path a listing
   *  takes — the venue's cleanup, the format peel, then `searchQuery`. */
  private val screeningMarkerListings: Seq[((models.Cinema, String), String)] = Seq(
    (models.KinoBajkaDarlowo, "BEZ KOŃCA 2D PL LOLO")                                                          -> "Bez końca",
    (models.KinoBajkaDarlowo, "VINCENT. LEGENDA OCEANU 2D DUB. SPS")                                           -> "Vincent. Legenda oceanu",
    (models.KinoCentrum3D, "Mity greckie i Odyseja premiera")                                       -> "Mity greckie i Odyseja",
    (models.HeliosOutletPark, "Godzilla Minus Zero (IMAX) - Event Projekt")                         -> "Godzilla Minus Zero",
    (models.HeliosRiviera, "Godzilla Minus Zero - Event Projekt")                                   -> "Godzilla Minus Zero",
    (models.Helios, "Godzilla Minus Zero IMAX (specjalny przedpremierowy pokaz nocny) - Event Projekt") -> "Godzilla Minus Zero",
    (models.KinoSokol, "LALKA - napisy dla osób nie(do)słyszących i PJM")                           -> "LALKA",
    (models.KinoSokol, "Lalka - napisy dla osób niedosłyszących")                                   -> "Lalka"
  )

  /** Each listing's search query is its `query`: the marker the extra rules strip is gone from it. */
  private def markersLeaveQuery(listings: Seq[(String, String)]) = {
    val titles = new TitleNormalizer(withExtras)
    listings.foreach { case (raw, query) =>
      withClue(s"searchQuery of '$raw': ")(listingQuery(titles, models.KinoCentrum3D, raw) shouldBe query)
    }
  }

  /** The seed rules alone search the marker along: no listing the parse does not read already reaches its `query`. */
  private def seedRulesLoseMarkers(listings: Seq[(String, String)]) = {
    val titles = new TitleNormalizer(seedOnly)
    listings.filterNot(l => readByTheParse(l._1))
      .filter { case (raw, query) => listingQuery(titles, models.KinoCentrum3D, raw) == query }.map(_._1) shouldBe empty
  }

  private def listingQuery(titles: TitleNormalizer, cinema: models.Cinema, raw: String): String =
    titles.searchQuery(titles.listingTitle(cinema, raw)._1)

  "A screening marker the 2026-10-07 recording billed" should "leave the listing's search query" in {
    val titles = new TitleNormalizer(withExtras)
    thePoint {
      screeningMarkerListings.foreach { case ((cinema, raw), query) =>
        withClue(s"searchQuery of '$raw' at ${cinema.displayName}: ")(listingQuery(titles, cinema, raw) shouldBe query)
      }
    }
  }

  it should "be load-bearing — the seed rules alone search the marker along" in {
    val titles = new TitleNormalizer(seedOnly)
    thePoint {
      screeningMarkerListings.foreach { case ((cinema, raw), query) =>
        withClue(s"seed searchQuery of '$raw': ")(listingQuery(titles, cinema, raw) should not be query)
      }
    }
  }

  // searchQuery re-cases a shouted title before the rules run, so the case guard cannot tell a venue's all-caps premiere
  // note from a shouted title ending in the word: both lose it. The note is what the venues bill; a shouted film titled
  // "… PREMIERA" is the cost, taken knowingly.
  it should "take a shouted title's PREMIERA as the venue's note" in {
    val titles = new TitleNormalizer(withExtras)
    thePoint {
      listingQuery(titles, models.KinoCentrum3D, "LALKA PREMIERA") shouldBe "Lalka"
      listingQuery(titles, models.KinoCentrum3D, "OSTATNIA PREMIERA") shouldBe "Ostatnia"
    }
  }

  it should "leave a film's own capitalised 'Premiera', a non-event parenthesis and the event words alone" in {
    thePoint {
      Seq("Ostatnia Premiera", "Nikt nie wie (Dziecięcy świat)", "Kino w 3D na sobotę",
        "Event Horizon", "Projekt Hail Mary").foreach { t =>
        withClue(s"search('$t') unchanged: ")(withExtras.search(t) shouldBe t)
      }
    }
  }

  /** Listings of the 2026-10-12 German recording whose TMDB query kept a screening marker
   *  (SearchQueryMarkersSpec over the recorded corpus): a preview / Vorpremiere billed before or after its film, and
   *  a language version written inside the title rather than at its end. Through the whole query path. */
  /** Listings the billing parse reads alone since the lookup query reads the billing's work (`BillingParse.work`): no
   *  title rule is load-bearing for them any more. */
  private val readByTheParse = Set("Preview: Dune: Part Three", "IMAX-Preview: Godzilla Minus Zero",
    "Early Fan Preview - Dune: Part Three", "OV: Early Fan Preview - Dune: Part Three 70mm", "CINEVILLE PREVIEW: LA BOLA NEGRA",
    "Prosecco Vorpremiere: Der Perfekte Urlaub", "Clayface - Vorpremiere am 25.10.2026",
    "Ghosts: The Possession of Button House - Parent & Baby", "Parent & Baby Screening: Sense & Sensibility - Cert PG",
    "Dementia Friendly: White Christmas - Cert U", "Early Fan Preview | Dune: Part Three", "Vorpremiere - Dune: Part Three",
    "Minotaurus | Preview Osteuropäische Filmtage 2026")

  private val germanScreeningMarkerListings: Seq[(String, String)] = Seq(
    "Preview: Dune: Part Three"                                             -> "Dune: Part Three",
    "IMAX-Preview: Godzilla Minus Zero"                                     -> "Godzilla Minus Zero",
    "Early Fan Preview - Dune: Part Three"                                  -> "Dune: Part Three",
    "OV: Early Fan Preview - Dune: Part Three 70mm"                         -> "Dune: Part Three",
    "CINEVILLE PREVIEW: LA BOLA NEGRA"                                      -> "La bola negra",
    "Der perfekte Urlaub - CineLady Preview"                                -> "Der perfekte Urlaub",
    "Dune: Part Three (Early Fan Preview)"                                  -> "Dune: Part Three",
    "Dune: Part Three (auch Early Fan Preview)"                             -> "Dune: Part Three",
    "Der Perfekte Urlaub (auch All Inclusive Preview)"                      -> "Der Perfekte Urlaub",
    "Dune: Part Three PREVIEW"                                              -> "Dune: Part Three",
    "Dune: Part Three EARLY FAN PREVIEW"                                    -> "Dune: Part Three",
    "Dune: Part Three Originalversion EARLY FAN PREVIEW"                    -> "Dune: Part Three",
    "3D Avengers: Doomsday Mitternachtspreview"                             -> "Avengers: Doomsday",
    "Prosecco Vorpremiere: Der Perfekte Urlaub"                             -> "Der Perfekte Urlaub",
    "Clayface Vorpremiere"                                                  -> "Clayface",
    "Dune: Part Three  Vorpremiere"                                         -> "Dune: Part Three",
    "CLUB KIDMonGay-Vorpremiere"                                            -> "CLUB KIDMonGay",
    // FilmRaum (DE prod 2026-10-13): the preview's date and time after a comma, where its "- Preview" sibling resolved.
    "Das Geheimnis der gestohlenen Maske, Preview am 25.10. um 15 Uhr"      -> "Das Geheimnis der gestohlenen Maske",
    // its weekday too (DE recording 38625654132: FilmRaum)
    "La bola negra , Preview am Mi. 18.11. um 20 Uhr"                        -> "La bola negra",
    "Clayface - Vorpremiere am 25.10.2026"                                  -> "Clayface",
    "Clayface (Preview 25.10. 20:00 Uhr)"                                   -> "Clayface",
    "Rascal Does Not Dream of a Dear Friend (OmU) - CineAnime"              -> "Rascal Does Not Dream of a Dear Friend - CineAnime",
    "Türkische Filmtage: Bildigin Gibi Degil (OmeU) - Not what you think"   -> "Türkische Filmtage: Bildigin Gibi Degil - Not what you think",
    "Halloween - Special: Shining (OmU) (Extended Cut)"                     -> "Halloween - Special: Shining (Extended Cut)",
    "Herr der Ringe Ext. OV Trilogie"                                       -> "Herr der Ringe Ext. Trilogie",
    "Spiderman - 2D engl OV Brand New Day -"                                -> "Spiderman - Brand New Day",
    "HARD BOILED -chin./engl.OmU-Nachtstudio-"                              -> "Hard Boiled",
    "BUGONIAOmU-Nachtstudio-engl.OmU"                                       -> "BUGONIA",
    "KitKatClub - Kinks of BerlinOmU-Nachtstudio - dtOmeU"                  -> "KitKatClub - Kinks of Berlin",
    "Corpus Delicti (deutsch with English subs)"                            -> "Corpus Delicti"
  )

  "A screening marker the 2026-10-12 German recording billed" should "leave the listing's search query" in {
    thePoint { markersLeaveQuery(germanScreeningMarkerListings) }
  }

  it should "be load-bearing — the seed rules alone search the marker along" in {
    thePoint { seedRulesLoseMarkers(germanScreeningMarkerListings) }
  }

  it should "leave a title that merely contains the words alone" in {
    thePoint {
      Seq("The Preview", "The Preview Man", "Previews of Coming Attractions", "Sneak Preview", "Jaws 3-D", "OVO", "Love Actually").foreach { t =>
        withClue(s"search('$t') unchanged: ")(withExtras.search(t) shouldBe t)
      }
    }
  }

  /** Listings of the afternoon re-record of 2026-10-12 (run 38251516862) whose TMDB query kept a screening marker
   *  (SearchQueryMarkersSpec over the recorded UK and DE corpora): a Q&A, a special audience, a box office's
   *  certificate, running time and matinee note, a restoration's cut; a preview or Vorpremiere in a new spelling, a
   *  version tag ahead of the film, a strand and its screen format. Through the whole query path. (A certificate or
   *  re-release mark ENDING the title, and a box office's running time and asterisked note, come off at ingest,
   *  FormatTags' — TitleFormatWordsSpec holds those.) */
  private val rerecordedScreeningMarkerListings: Seq[(String, String)] = Seq(
    "HeadKandy: Beyond the Chair plus Live Q&A"                             -> "HeadKandy: Beyond the Chair",
    "This Is Pete plus live Q&A"                                            -> "This Is Pete",
    "3000 Feet +Live Q&A"                                                   -> "3000 Feet",
    "Beavers, Beavers, Beavers +Q&A"                                        -> "Beavers, Beavers, Beavers",
    "It's Nice Up North +Q&A with Graham Fellows"                           -> "It's Nice Up North",
    "Postcards from the Peaks & We Wild Camp +Q&A"                          -> "Postcards from the Peaks & We Wild Camp",
    "Doc 'n Roll: KING OF THEM ALL - The Story of King Records+ Q&A"        -> "Doc 'n Roll: King Of Them All - The Story of King Records",
    "Doc'n'Roll FF: KitKatClub: Kinks of Berlin + Q&A (zoom)"               -> "Doc'n'Roll FF: KitKatClub: Kinks of Berlin",
    "The Comic Strip Presents... PART 2 screenings + Q&A (18)"              -> "The Comic Strip Presents... PART 2",
    "Delupi (London Breeze Film Festival UK Premiere + Q&A)"                -> "Delupi",
    "Man Baby (London Breeze Film Festival Preview + Q&A + Props Table)"    -> "Man Baby",
    "Arrietty  (Dubbed) - Relaxed Screening"                                -> "Arrietty",
    "Wildwood - Relaxed Screening"                                          -> "Wildwood",
    "Ghosts: The Possession of Button House - Parent & Baby"                -> "Ghosts: The Possession of Button House",
    "Parent & Baby Screening: Sense & Sensibility - Cert PG"                -> "Sense & Sensibility",
    "Dementia Friendly: White Christmas - Cert U"                           -> "White Christmas",
    "Silver Screen: Holy Days - Cert 12A"                                   -> "Holy Days",
    "Dracula (1958) 4K Restoration - Cert 12A"                              -> "Dracula (1958)",
    "DRACULA (Hammer 1958) 4K Restoration - Directors Cut"                  -> "DRACULA (Hammer 1958)",
    "Dune: Part Three \"Early Fan Preview\""                                -> "Dune: Part Three",
    "Early Fan Preview | Dune: Part Three"                                  -> "Dune: Part Three",
    "Vorpremiere - Dune: Part Three"                                        -> "Dune: Part Three",
    "Minotaurus | Preview Osteuropäische Filmtage 2026"                     -> "Minotaurus",
    "Frauenfilmfestival | 2D Fassaden"                                      -> "Fassaden",
    "Rittergarten | 2D H wie Habicht"                                       -> "H wie Habicht",
    "Senioren | 2D Ach, diese Lücke, diese entsetzliche Lücke"              -> "Ach, diese Lücke, diese entsetzliche Lücke"
  )

  "A screening marker the 2026-10-12 afternoon re-record billed" should "leave the listing's search query" in {
    thePoint { markersLeaveQuery(rerecordedScreeningMarkerListings) }
  }

  it should "be load-bearing — the seed rules alone search the marker along" in {
    thePoint { seedRulesLoseMarkers(rerecordedScreeningMarkerListings) }
  }

  /** Listings of the 2026-11 UK / US recordings whose query kept a marker (SearchQueryMarkersSpec): a restoration note
   *  a box office closed with one bracket too many, a "4K Restoration" print tag billed between a series and its bill,
   *  and a Q&A after "plus" naming who gives it — the "+" and "with" spellings of the same tail beside it. */
  private val novemberScreeningMarkerListings: Seq[(String, String)] = Seq(
    "Rocky (50th Anniversary, 4K Restoration))"                               -> "Rocky",
    "Arrietty (4K Restoration))"                                              -> "Arrietty",
    "Thunderbirds 4K Restoration Bill Altantic Inferno and Attack of the Alligators!" ->
      "Thunderbirds Bill Altantic Inferno and Attack of the Alligators!",
    "The Family Recipe Plus Director Q&A"                                     -> "The Family Recipe",
    "Premature plus Writer/Director Q&A"                                      -> "Premature",
    "The Model with Director Q&A"                                             -> "The Model",
    "Voices of the Shenandoah River with Q&A"                                 -> "Voices of the Shenandoah River"
  )

  "A screening marker the 2026-11 recordings billed" should "leave the listing's search query" in {
    val titles = new TitleNormalizer(withExtras)
    thePoint {
      novemberScreeningMarkerListings.foreach { case (raw, query) =>
        withClue(s"searchQuery of '$raw': ")(listingQuery(titles, models.KinoCentrum3D, raw) shouldBe query)
      }
    }
  }

  it should "leave a title holding the words, and a restoration billed with something after it, alone" in {
    val titles = new TitleNormalizer(withExtras)
    Seq("Q&A with the Director", "The Director", "Plus One", "With Love").foreach { t =>
      withClue(s"searchQuery of '$t': ")(listingQuery(titles, models.KinoCentrum3D, t) shouldBe t)
    }
    listingQuery(titles, models.KinoCentrum3D, "Arrietty - 4k Restoration - subtitled") shouldBe "Arrietty"
    val bill = "CICADA MUSIC VIDEO WITH LIVE Q&A + WICKER MAN (1973) DOUBLE FEATURE"
    thePoint {
      withClue("the Q&A tail stops at the next film billed: ")(listingQuery(titles, models.KinoCentrum3D, bill).toLowerCase(java.util.Locale.ROOT) should include("wicker man"))
    }
  }

  it should "drop a stray ')' only where the brackets before it balance, never a nested note's own close" in {
    val titles = new TitleNormalizer(withExtras)
    thePoint {
      listingQuery(titles, models.KinoCentrum3D, "Rocky (1976) (4K Restoration))") shouldBe "Rocky (1976)"
      // closed once for each bracket it opened: no ')' is stray, and dropping one cut the query to "Rocky (Anniversary Night"
      Seq("Rocky (Anniversary Night (Q&A))", "Arrietty (Showing (4K Restoration))").foreach { t =>
        val query = listingQuery(titles, models.KinoCentrum3D, t)
        withClue(s"searchQuery of '$t' -> '$query': ")(query.count(_ == '(') shouldBe query.count(_ == ')'))
      }
    }
  }

  it should "leave a film whose title merely holds the words, and a format tag after a pipe, alone" in {
    val titles = new TitleNormalizer(withExtras)
    thePoint {
      Seq("Silver Screen", "Plus One", "The Parent Trap", "Relaxed", "M*A*S*H", "Ocean's Eleven", "Jaws 3-D",
        "Apollo 13", "Vorpremiere").foreach { t =>
        withClue(s"search('$t') unchanged: ")(withExtras.search(t) shouldBe t)
      }
      listingQuery(titles, models.KinoCentrum3D, "Lalka | 2D DUBBING") shouldBe "Lalka"
    }
  }

  // The search strips for a box office's asterisked note, bracketed running time and certificate read the ingest
  // peel's own shapes (TitleRulePlaceholders' ASTERISK_NOTE, RUNTIME_MINS, CERT_NOTE), so the two never disagree on
  // where a note ends: before, the rule took any character between asterisks ("*3D*") and no "(100 mins.)",
  // "(Certificate 15)" or "( 15 )", which FormatTags did.
  "A box office's note the ingest peels" should "come off the search query exactly as FormatTags takes it" in {
    thePoint {
      Seq(
        "Pressure *3D*"           -> "Pressure *3D*",
        "Pressure *MATINEE*"      -> "Pressure",
        "Digger (100 mins.)"      -> "Digger",
        "Digger (Certificate 15)" -> "Digger",
        "Digger ( 15 )"           -> "Digger",
        "Digger (12A TBC) (2026)" -> "Digger (2026)"
      ).foreach { case (raw, stripped) =>
        withClue(s"FormatTags.peel('$raw'): ")(FormatTags.peel(raw).title shouldBe stripped)
        withClue(s"search('$raw'): ")(withExtras.search(raw) shouldBe stripped)
      }
    }
  }

  /** Listings of the 2026-10-13 recording (run 38326582997) whose TMDB query kept a screening marker
   *  (SearchQueryMarkersSpec over the recorded UK and DE corpora). Each night's recording brings its venues' new
   *  spellings of the same few notes, so these are held by SHAPE rather than by spelling: a segment — bracketed, after
   *  a separator, or after a certificate — made of nothing but a screening note's words; a Q&A clause from its
   *  connector on; a print tag ahead of a strand or the film; a subtitle note in brackets. Through the whole query path. */
  private val screeningNoteListings: Seq[(String, String)] = Seq(
    "Labyrinth (Relaxed Screening)"                                          -> "Labyrinth",
    "Queen at Sea (Relaxed Screening)"                                       -> "Queen at Sea",
    "Monster Mia: Autism Friendly"                                           -> "Monster Mia",
    "Planes, Trains and Automobiles (Dementia Friendly Screening)"           -> "Planes, Trains and Automobiles",
    "Springsteen: Deliver Me from Nowhere (Dementia Friendly Screenng)"      -> "Springsteen: Deliver Me from Nowhere",
    "The Devil Wears Prada (dementia friendly screening)"                    -> "The Devil Wears Prada",
    "The Wizard of Oz (Dementia Friendly)"                                   -> "The Wizard of Oz",
    "Sense and Sensibility (PG) PARENT & BABY"                               -> "Sense and Sensibility",
    "The Incomer (12A) PARENT & BABY"                                        -> "The Incomer",
    "Whisper of the Heart (English Dub, 4K Restoration)"                     -> "Whisper of the Heart",
    "The Uprising & Paul Greengrass Q&A"                                     -> "The Uprising",
    "Once Upon A Time In Suffolk - with Q&A and optional Ely Walking Tour"   -> "Once Upon A Time In Suffolk",
    "Forty Years of Handsworth Songs: Film Screening and Q&A Panel"          -> "Forty Years of Handsworth Songs",
    "La Boum 4K - FFFL"                                                      -> "La Boum",
    "Black Christmas (1974) [35mm] - Dirt in the Gate Movies"                -> "Black Christmas (1974)",
    "The Odyssey (2026) [35mm] - Dirt in the Gate Movies"                    -> "The Odyssey (2026)",
    "4K Film: Dracula: The Cut They Tried To Bury"                           -> "Dracula: The Cut They Tried To Bury",
    "4K Film: Ken Russell's The Devils"                                      -> "Ken Russell's The Devils",
    "We Are All Strangers (Mandarin with engl.Sub)"                          -> "We Are All Strangers",
    "Possible Love (koreanisch mit engl.UT)"                                 -> "Possible Love",
    "Gohan - Drei Leben auf vier Pfoten (thailändisch mit dt.UT)"            -> "Gohan - Drei Leben auf vier Pfoten",
    "Vaterland (deutsch with English subs)"                                  -> "Vaterland"
  )

  "A screening note the 2026-10-13 recording billed" should "leave the listing's search query" in {
    val titles = new TitleNormalizer(withExtras)
    thePoint {
      screeningNoteListings.foreach { case (raw, query) =>
        withClue(s"searchQuery of '$raw': ")(listingQuery(titles, models.KinoCentrum3D, raw) shouldBe query)
      }
    }
  }

  it should "be load-bearing — the seed rules alone search the note along" in {
    val titles = new TitleNormalizer(seedOnly)
    thePoint {
      screeningNoteListings.foreach { case (raw, query) =>
        withClue(s"seed searchQuery of '$raw': ")(listingQuery(titles, models.KinoCentrum3D, raw) should not be query)
      }
    }
  }

  it should "leave a film whose own title holds a note's words, a Q&A or an ampersand alone" in {
    thePoint {
      Seq("Friendly Fire", "Relaxed", "The Parent Trap", "Dune: Part Two", "Romeo & Juliet", "Live and Let Die", "Screen Test",
        "The Film", "Sub Rosa", "Wa Wa", "Fast & Furious", "Planes, Trains and Automobiles", "Screening: The Film").foreach { t =>
        withClue(s"search('$t') unchanged: ")(withExtras.search(t) shouldBe t)
      }
      // A Q&A after a colon or an ampersand takes only itself: the words before it may be the film's own.
      withExtras.search("Dune: Part Two Q&A") should startWith ("Dune: Part Two")
      withExtras.search("Romeo & Juliet Q&A") should startWith ("Romeo & Juliet")
    }
  }

  /** Recording 38342304766: an introduction clause — its connector, the introduction and whoever gives it, and any Q&A
   *  billed after it — held by its SHAPE, so a Q&A behind an introduction leaves with it. */
  private val introductionClauseListings: Seq[(String, String)] = Seq(
    "Spotlight on Cinema: “The Peasants” with Introduction by Dylan Mayer AND post-screening Q&A with writers/directors DK Welchman and Hugh Welchman" ->
      "Spotlight on Cinema: “The Peasants\"",
    "2026 LHFF Spotlight on Cinema: “Revenge” with Introduction by Dylan Mayer" -> "Spotlight on Cinema: “Revenge\"",
    "Spooked: Videodrome (18) - Introduction with Johnathan Ilott"            -> "Spooked: Videodrome",
    "Heat + Recorded Introduction by Michael Mann"                            -> "Heat",
    "Paris, Texas - with an introduction from Wim Wenders and Q&A"            -> "Paris, Texas",
    "Aftersun & post-screening Q&A with Charlotte Wells"                      -> "Aftersun")

  "An introduction clause the 2026-10-13 recording billed" should "leave the listing's search query" in {
    val titles = new TitleNormalizer(withExtras)
    thePoint {
      introductionClauseListings.foreach { case (raw, query) =>
        withClue(s"searchQuery of '$raw': ")(listingQuery(titles, models.KinoCentrum3D, raw) shouldBe query)
      }
    }
  }

  /** Recording 38350852334's UK listings that production identified and the replay split off their film (the
   *  convergence leg's per-film diff): a venue's decoration the query kept — a festival's name ahead of the film, its
   *  acronym after it, a film club, a certificate and the year's last two digits, any "<who>-friendly" audience and
   *  SEND. Held by shape, through the whole query path. */
  private val venueDecorationListings: Seq[(String, String)] = Seq(
    "Purbeck Film Festival - Fargo"                         -> "Fargo",
    "Purbeck Film Festival - The Last Viking"               -> "The Last Viking",
    "BFI London Film Festival 2026: Fjord"                  -> "Fjord",
    "A Man of His Time FFFL"                                -> "A Man of His Time",
    "Coward - FFFL"                                         -> "Coward",
    "Fatherland - Film Club"                                -> "Fatherland",
    "Kokuho - Film Club"                                    -> "Kokuho",
    "De Gaulle Liberté (15) 26"                             -> "De Gaulle Liberté",
    "Heart of the Beast (12a) 26"                           -> "Heart of the Beast",
    "George Michael: The Faith Tour (TBC) 26"               -> "George Michael: The Faith Tour",
    "SEND: Avengers: Doomsday"                              -> "Avengers: Doomsday",
    "BABY FRIENDLY: Sense and Sensibility"                  -> "Sense and Sensibility",
    "SENSORY FRIENDLY: Sense and Sensibility"               -> "Sense and Sensibility",
    "Family-Friendly: Toy Story 5"                          -> "Toy Story 5",
    "Sense and Sensibility - Baby Friendly"                 -> "Sense and Sensibility",
    "Forgotten Island - Sensory Friendly Screening"         -> "Forgotten Island")

  "A venue's decoration production saw past" should "leave the listing's search query" in {
    val titles = new TitleNormalizer(withExtras)
    thePoint {
      venueDecorationListings.foreach { case (raw, query) =>
        withClue(s"searchQuery of '$raw': ")(listingQuery(titles, models.KinoCentrum3D, raw) shouldBe query)
      }
    }
  }

  it should "leave a film whose own title holds a festival, a club, a friendly or a capitalised tag alone" in {
    val titles = new TitleNormalizer(withExtras)
    thePoint {
      Seq("Fight Club", "The Breakfast Club", "Friendly Fire", "Send Help", "Send Me No Flowers", "HANDS OFF", "SIDE EFFECT",
        "Banff Mountain Film Festival", "Folkestone Film Festival", "Bad Film Club", "Apollo 13", "Blade Runner 2049",
        // a festival's own event behind its banner searches whole, not as a film of the event's name
        "Unrestricted View Horror Film Festival 2026: Opening Night", "Purbeck Film Festival - Shorts Social").foreach { t =>
        withClue(s"searchQuery of '$t': ")(listingQuery(titles, models.KinoCentrum3D, t).toLowerCase(java.util.Locale.ROOT) shouldBe t.toLowerCase(java.util.Locale.ROOT))
      }
    }
  }

  it should "leave a film whose own title is an introduction, or bills one with no connector, alone" in {
    thePoint {
      Seq("An Introduction to Love", "Introduction", "The Introduction", "Introduction by Fire", "Q&A", "Romeo & Juliet",
        "Intro with Strangers").foreach { t =>
        withClue(s"search('$t') unchanged: ")(withExtras.search(t) shouldBe t)
      }
    }
  }

  /** Listings of the 2026-10-08 UK recording whose TMDB query kept a screening marker: a Showcase
   *  re-release billed with its print and an anniversary note, in either order. Through the whole query path. */
  private val anniversaryReleaseListings: Seq[((models.Cinema, String), String)] = Seq(
    (models.UkRoster("ShowcaseDeLuxReading"), "Donnie Darko 4K (25th Anniversary)")           -> "Donnie Darko",
    (models.UkRoster("ShowcaseBristolAvonmeads"), "SCREAM (30th Anniversary, 4K Restoration)") -> "SCREAM"
  )

  "An anniversary re-release the 2026-10-08 UK recording billed" should "search the bare film" in {
    val titles = new TitleNormalizer(withExtras)
    thePoint {
      anniversaryReleaseListings.foreach { case ((cinema, raw), query) =>
        withClue(s"searchQuery of '$raw' at ${cinema.displayName}: ")(listingQuery(titles, cinema, raw) shouldBe query)
      }
    }
  }

  it should "be load-bearing — the seed rules alone search the note along" in {
    val titles = new TitleNormalizer(seedOnly)
    thePoint {
      anniversaryReleaseListings.foreach { case ((cinema, raw), query) =>
        withClue(s"seed searchQuery of '$raw': ")(listingQuery(titles, cinema, raw) should not be query)
      }
    }
  }

  it should "never leave the anniversary's number behind for the year extractor" in {
    val titles = new TitleNormalizer(withExtras)
    thePoint {
      Seq("Donnie Darko 4K (25th Anniversary)", "SCREAM (30th Anniversary, 4K Restoration)",
        "Jaws (50th Anniversary)", "Alien (1979) (45th Anniversary Re-release)").foreach { raw =>
        val q = listingQuery(titles, models.UkRoster("ShowcaseDeLuxReading"), raw)
        withClue(s"searchQuery of '$raw' = '$q': ")(q should not include regex ("""\d{2}(?:st|nd|rd|th)|Anniversary"""))
      }
    }
  }

  it should "leave a film's own parenthesis, and a title that is an anniversary, alone" in {
    thePoint {
      Seq("The Anniversary", "Anniversary (2025)", "Wallace & Gromit: The Wrong Trousers (Restored)",
        "Night of the Living Dead (1968)", "Happy Anniversary").foreach { t =>
        withClue(s"search('$t') unchanged: ")(withExtras.search(t) shouldBe t)
      }
    }
  }

  "ExtraTitleRules per-cinema rules" should "strip venue-specific junk for the owning cinema" in {
    thePoint {
      perCinemaCases.foreach { case ((slug, raw), clean) =>
        withClue(s"perCinema('$slug', '$raw'): ")(withExtras.perCinema(TitleRuleKey(slug), raw) shouldBe clean)
      }
    }
  }

  it should "be load-bearing — the seed rules alone leave the raw title intact" in {
    thePoint {
      perCinemaCases.foreach { case ((slug, raw), _) =>
        withClue(s"seedOnly.perCinema('$slug', '$raw'): ")(seedOnly.perCinema(TitleRuleKey(slug), raw) shouldBe raw)
      }
    }
  }

  it should "only fire for the owning cinema, not a cinema without that rule" in {
    thePoint {
      perCinemaCases.foreach { case ((_, raw), _) =>
        withClue(s"perCinema('some-other-cinema', '$raw'): ")(
          withExtras.perCinema(TitleRuleKey("some-other-cinema"), raw) shouldBe raw)
      }
    }
  }

  /** Helios brands its event screenings in the LISTING title, so the venue reports a
   *  spelling no other cinema uses. Cinema City's detail page gives the plain title,
   *  both resolve to the same tmdbId, and with two merge keys the staging fold
   *  collapsed one into the other on EVERY scrape — the source keeps reporting the
   *  banner, so the row is re-created and re-folded for ever. 31 slots rewritten per
   *  pass, which is what stopped the Polish convergence leg converging once per-film
   *  detail was fetched. One key, no fold — taken at ingest by the chain's own rule,
   *  not by a global fold of a name only Helios bills. */
  "The Helios event-branding suffix" should "come off a Helios listing, in any case, onto the plain film's key" in {
    val plain = "GHOST: 2 Big To Rig"
    thePoint {
      Seq("GHOST: 2 Big To Rig w Helios na Scenie", "GHOST: 2 Big To Rig W HELIOS NA SCENIE").foreach { decorated =>
        withClue(s"perCinema('helios', '$decorated'): ")(withExtras.perCinema(TitleRuleKey("helios"), decorated) shouldBe plain)
      }
      withClue("the seed's exact-case tag alone must NOT take the all-caps billing (otherwise this test proves nothing): ") {
        seedOnly.perCinema(TitleRuleKey("helios"), "GHOST: 2 Big To Rig W HELIOS NA SCENIE") should not be plain
      }
    }
  }

  it should "stay on another cinema's listing: the rule is Helios's, not every venue's" in {
    val decorated = "GHOST: 2 Big To Rig w Helios na Scenie"
    thePoint {
      withExtras.perCinema(TitleRuleKey("multikino"), decorated) shouldBe decorated
      mergeKey(withExtras, decorated) should not be mergeKey(withExtras, "GHOST: 2 Big To Rig")
    }
  }

  it should "leave a film whose own title merely contains those words alone" in {
    val innocent = "Wieczór w Helios na Scenie Głównej"
    thePoint {
      mergeKey(withExtras, innocent) shouldBe mergeKey(seedOnly, innocent)
    }
  }
}

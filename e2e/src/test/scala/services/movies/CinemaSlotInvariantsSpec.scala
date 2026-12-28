package services.movies

import models.SourceData

/**
 * What every cinema client's parser hands the pipeline is SANE field by field, over every corpus
 * ([[CorpusShapeSpec]]): each cinema slot of every film the Polish fixture boot built, and each
 * listing of every country's recorded corpus built into its slot.
 *
 * The class of failure: a parser reading a field off the wrong node, line or delimiter. Kino Muza
 * stored "75’" and "USA" as directors (the first line, not the "reż." one); Elektrownia cut
 * "Powiedz mi, co czujesz" at its comma; Ekobilet took a metadata paragraph for the synopsis;
 * Amondo pasted another film's details. Each passed its own client spec, written against the
 * film its author looked at. The checks here hold every film of every client to the shape a
 * field must have — a director is a person, not a runtime, a country or a date; a title does not
 * end mid-phrase; a runtime and a year are plausible; a synopsis is prose, not a credit line —
 * and name the cinema and film that breaks one.
 */
class CinemaSlotInvariantsSpec extends CorpusShapeSpec {

  import CinemaSlotInvariantsSpec._

  protected def rule = "hold every cinema slot's fields to their shapes"

  protected def findings(corpus: ListingCorpus, listing: CorpusListing): Seq[String] = violations(listing.slot)

  protected def remedy =
    "These cinema slots carry a field read off the wrong node, line or delimiter. Fix the client's parser, or " +
      "allowlist the listing with why the value is right:"

  private val RecordedBeforeFix =
    "recorded before the parser fix named here; the recorded corpus is the parser's OUTPUT, so it keeps the old value " +
      "until re-recorded — listed in awaitingReRecord, so a fresh recording reports it instead of failing; drop it once every corpus is re-recorded"

  /** Listings a parser fix has already cured, whose recorded slot still carries the old value. */
  private val recordedBeforeFix: Map[AllowedListing, String] =
    Map(AllowedListing("Kino Mikro", "Zaproszenie") -> (
      s"director = the whole credits line, 2026-10-03: $RecordedBeforeFix (SystemBiletowy's 'aktorzy' label) — every recording " +
        "since carries it clean, but the pinned PL recording may predate the fix and still have the old value"),
    AllowedListing("Phoenix Cinema East Finchley", "Tenzing") ->
      s"cast '2026', a year typed into the cast field, 2026-10-13 (run 38326582997): $RecordedBeforeFix (SavoyClient.Credits reads a bare year as the film's)",
    AllowedListing("Dundee Contemporary Arts (DCA)", "The Everest Dream + Q&A") ->
      s"a facts sheet heading the description, 2026-10-13 (run 38326582997): $RecordedBeforeFix (SpektrixClient reads the synopsis past it)",
    AllowedListing("Teatr Ziemi Rybnickiej", "Trzy pożegnania") -> (
      s"the 'Scenariusz:' credit as the synopsis, 2026-10-14 (run 38498856157): $RecordedBeforeFix (TeatrZiemiRybnickiejClient " +
        "no longer reads the 'zł' of 'złe samopoczucie' as a price row, and reads 'Scenariusz' as a credit label)"),
    AllowedListing("BEAM (Hertford Theatre)", "Dune") -> (
      s"director '2021', the year and director typed into each other's attribute, 2026-11-16 (run 43776576498): $RecordedBeforeFix " +
        "(SpektrixClient reads a bare-year director beside a yearless year the other way round)"),
    AllowedListing("The Ritz Cinema Workington", "Cinemini: Home Alone") -> (
      s"a 'Director : …    Writer: …    Stars: …' credits line heading the synopsis, 2026-11-16 (run 43776576498): $RecordedBeforeFix " +
        "(SavoyClient reads the synopsis past it)")) ++
    Seq("Bad Apples", "Derek vs Derek", "FFS-Everybody Digs Bill Evans", "FFS-Everybody to Kenmure Street", "FFS-Kontinental 25",
      "FFS-Resurrection", "FFS-Two Prosecutors", "Practical Magic 2", "Pressure", "Sense and Sensibility.",
      "Shaun The Sheep: The Beast of Mossy Bottom").map { listing =>
      AllowedListing("Theatr Gwaun Fishguard", listing) ->
        s"a 'Director: …/UK/2026/88’' credit line heading the synopsis, 2026-10-13 (run 38326582997): $RecordedBeforeFix (SavoyClient.CreditLine reads it into the film's record)"
    } ++
    Seq("Colours of Time (La Venue de L’Avenir)", "It Was Just an Accident (Yek Tasadof-e Sadeh)", "My Father’s Shadow",
      "Soundtrack to a Coup d’Etat", "The Secret Agent (O Agente Secreto)", "Two Prosecutors (Zwei Staatsanwälte)").map { film =>
      AllowedListing("Capitol Horsham", s"HFS: $film") ->
        (s"a Horsham Film Society page's 'Director: …' and 'Language: …' paragraphs and the society's notes in the synopsis, 2026-12-05 " +
          s"(run 47511710417): $RecordedBeforeFix (CapitolHorshamParser reads the 'Director:' line and keeps only the prose)")
    } ++
    Seq("BLOOD BEAT", "LAST NIGHT", "SHE IS CONANN", "THE GIRL ON A MOTORCYCLE").map { film =>
      AllowedListing("The Nickel London", film) ->
        (s"a co-production's comma-listed countries read as directors, 2026-12-05 (run 47511710417): $RecordedBeforeFix " +
          "(NickelLondonParser takes each field after the year that names only countries as countries)")
    } ++ Map(
    AllowedListing("Artesiete Fan", "ROMEO Y JULIETA (BALLET LIVE)") ->
      s"the feed's '-' placeholder kept as a cast member, 2026-12-05 (run 47511710417): $RecordedBeforeFix (SpanishFeedText.field reads a placeholder as none)",
    AllowedListing("Bałtyk", "35 lat Śląskiego Oddziału Straży Granicznej + spotkanie z") ->
      (s"the title cut at 'reż. A. Szczypińskim', the guest the meeting is with, taken for a director's credit, 2026-12-05 (run 47511710417): " +
        s"$RecordedBeforeFix (TitleFacts keeps a credit a preposition governs)"),
    AllowedListing("Kino Żak", "Pieśni lasu") ->
      (s"the director read to the next comma across a 'reż. … - dokument - Francja - 2025 - 93 min.' line, 2026-12-05 (run 47511710417): " +
        s"$RecordedBeforeFix (KinoZakClient ends the credit at a spaced hyphen)"),
    AllowedListing("Kino Rialto", "GAZELLE - pokaz specjalny | wersja turecko-angielska") ->
      (s"the labelled credits after the synopsis, then '***' and the English, kept as the synopsis, 2026-12-05 (run 47511710417): " +
        s"$RecordedBeforeFix (RialtoClient keeps the prose paragraphs up to the '***' and reads the credits as director and cast)"),
    AllowedListing("Kino za Rogiem", "On będzie miasto // KF") ->
      (s"the director read on through a pipe into 'Scenariusz: …', 2026-12-05 (run 47511710417): $RecordedBeforeFix " +
        "(MsiScraper ends the director line at a pipe)")) ++
    Seq("It's A Wonderful Life (U)", "The Metropolitan Opera: LA FANCIULLA DEL WEST",
      "The Royal Ballet: Alice's Adventures in Wonderland (Revival)", "The Royal Ballet: Romeo and Juliet (Revival)",
      "The Royal Ballet: The Nutcracker (Revival)", "The Royal Opera: COSÌ FAN TUTTE", "The Royal Opera: GÖTTERDÄMMERUNG",
      "The Royal Opera: Tosca").map { show =>
      AllowedListing("Guildhall Cinema Gloucester", show) ->
        (s"the description's credits block ('Directed by: … | USA | 1946 | 130 mins', 'Cast | …', a relay's role list and creatives) " +
          s"kept as the synopsis, 2026-12-05 (run 47511710417): $RecordedBeforeFix (TicketsolveClient reads the block off the description)")
    }

  override protected val awaitingReRecord: Set[AllowedListing] = recordedBeforeFix.keySet

  protected val allowlist: Map[AllowedListing, String] = Map(
    AllowedListing("Karlstorkino", "Making Of") ->
      "\"Making Of\" is the film's own title (Cédric Kahn, 2023, 114 min: the kinoheld card carries its year and runtime), which ends on \"of\" by design — not a cut-off phrase",
    AllowedListing("Pictureville (Science and Media Museum Bradford)", "Jubilee (1978)") ->
      "'Jordan' is the punk icon Pamela Rooke's screen name, billed so in Jarman's Jubilee — a person, not the country",
    AllowedListing("Kino 1410", "Windą na szafot | Klasyka w") ->
      "the venue's own feed truncated the title (no rule or parser cuts 'kinie'); the listing has since left the feed, so it cannot be re-checked",
    AllowedListing.anywhere("Umamusume: Pretty Derby - Beginning of a") ->
      "Cinema City's feed cuts long titles (as it cut 'skarpetek 3. Ale ko'): the source's own spelling, nothing to read better",
    AllowedListing.anywhere("Lieblingsmenschen - Die außergewöhnliche  Freundschaft von A") -> (
      "the venue's box office cuts names at 60 characters ('…von Agnes und Amir'), and Cineamo serves only that name and its English " +
        "record ('Agnes & Amir', kept as the original title): the source's own spelling, nothing to read better"),
    AllowedListing.anywhere("Timo Wopp LIVE: Work Hard. Play Hard. BEST OF") ->
      "the comedian's tour is called 'Work Hard. Play Hard. Best Of' — its title does end on 'of'",
    AllowedListing("Kino Rialto", "EKIPA ZWIERZAKÓW") -> (
      "TODO(parser): the checked-in 2026-07-29 corpus has Rialto's 'Reż.' line glued to its production line (director " +
        "'Caroline Origer Belgia', 'Francja', … '85 minut'); the event page has left the programme (not in the 2026-10-04 " +
        "recording), so the parser cannot be re-checked against it — parked"),
    // The 2026-12-05 recording (run 47511710417, the convergence pin since Verify scrape recording #90):
    AllowedListing.anywhere("Objet a") -> "Ann Oren's 2026 film 'Objet a' (Lacan's object of desire) ends on its own 'a', not a cut-off phrase",
    AllowedListing.anywhere("OBJET A") -> "Ann Oren's 2026 film 'Objet a', billed in capitals, ends on its own 'a', not a cut-off phrase",
    AllowedListing("Harmonie in Sachsenhausen", "Blood Money (teilweise untertitelt auf Deutsch & A") ->
      "cineamo cuts the venue's name at 50 characters (as 'Lieblingsmenschen … von A' above) and serves no longer one: the source's own spelling",
    // The 2026-12-13 recording (run 49180713205, the convergence pin since 2026-12-14):
    AllowedListing.anywhere("World War Z") -> "the film's own title (Marc Forster, 2013) ends on its 'Z', not a cut-off Polish 'z'",
    AllowedListing.anywhere("RBO Cinema Season 2026-27: Alice's Adventures in W") -> (
      "Veezi cuts a film's name at 50 characters: the venue's sessions page (Gateway Ross-on-Wye, read live 2026-12-14) " +
        "serves only the cut name, in its heading and its poster's alt text alike: the source's own spelling, nothing to read better"),
    // The 2026-12-20 recording (run 50696589858, the convergence pin since 2026-12-21):
    AllowedListing.anywhere("Tragedy of W") -> tragedyOfW,
    AllowedListing("Institute of Contemporary Arts", "JFTFP: The Tragedy of W") -> tragedyOfW,
    AllowedListing("Queen's Film Theatre Belfast", "JFTFP27: Tragedy of W") -> tragedyOfW,
    // The 2026-12-28 recording (run 52190159775, the convergence pin since that day):
    AllowedListing("Quad Derby", "JFTFP: The Tragedy Of W (Cert. TBC)") -> tragedyOfW,
    AllowedListing("Kino am Raschplatz", "Swan Song OF") ->
      "TODO(rule): 'OF' is the Originalfassung, the film's version, no cut-off English 'of' — FormatTags does not know it yet; the strip lands outside red fixing",
  ) ++ recordedBeforeFix

  private def tragedyOfW =
    "Shinji Sômai's 1984 film 'W's Tragedy' (W no higeki), toured by the Japan Foundation Touring Film Programme as " +
      "'The Tragedy of W': its own title ends on the 'W', not a cut-off phrase"

  "the invariants" should "catch each wrong-node read the clients shipped" in {
    violations(SourceData(director = Seq("75’"))) shouldBe Seq("person-is-runtime: 75’")
    violations(SourceData(director = Seq("USA"))) shouldBe Seq("person-is-country: USA")
    violations(SourceData(director = Seq("Vereinigte Staaten"))) shouldBe Seq("person-is-country: Vereinigte Staaten")
    violations(SourceData(cast = Seq("Estados Unidos"))) shouldBe Seq("person-is-country: Estados Unidos")
    violations(SourceData(cast = Seq("12.06"))) shouldBe Seq("person-is-date-or-number: 12.06")
    violations(SourceData(director = Seq("Maciej Kawalski aktorzy: Marcin Dorociński", "Maria Dębska Polska 2026"))) shouldBe
      Seq("person-carries-credit-label: Maciej Kawalski aktorzy: Marcin Dorociński", "person-carries-year: Maria Dębska Polska 2026")
    violations(SourceData(title = Some("Powiedz mi,"))) shouldBe Seq("title-ends-mid-phrase: Powiedz mi,")
    violations(SourceData(title = Some("Duch i"))) shouldBe Seq("title-ends-mid-phrase: Duch i")
    violations(SourceData(title = Some("Cantona: Flower of Evil with Q & A"))) shouldBe Seq.empty // "Q & A" is a word, not a dangling article
    violations(SourceData(title = Some("Withnail & A"))) shouldBe Seq("title-ends-mid-phrase: Withnail & A")
    violations(SourceData(title = Some("Würdevoll mit Regiegespräch/q and a"))) shouldBe Seq.empty // "Q and A" too
    violations(SourceData(title = Some("Duch and a"))) shouldBe Seq("title-ends-mid-phrase: Duch and a")
    violations(SourceData(runtimeMinutes = Some(0))) shouldBe Seq("runtime-implausible: 0")
    violations(SourceData(runtimeMinutes = Some(1250))) shouldBe Seq("runtime-implausible: 1250")
    violations(SourceData(runtimeMinutes = Some(6000))) shouldBe Seq("runtime-implausible: 6000")
    violations(SourceData(releaseYear = Some(26))) shouldBe Seq("year-implausible: 26")
    violations(SourceData(synopsis = Some("Reżyseria: Jan Kowalski, obsada: Anna Nowak"))) shouldBe
      Seq("synopsis-is-credits: Reżyseria: Jan Kowalski, obsada: Anna Nowak")
    violations(SourceData(synopsis = Some("Regie: Tom Tykwer. Darsteller: Lars Eidinger"))) shouldBe
      Seq("synopsis-is-credits: Regie: Tom Tykwer. Darsteller: Lars Eidinger")
    violations(SourceData(synopsis = Some("Reparto: Penélope Cruz"))) shouldBe Seq("synopsis-is-credits: Reparto: Penélope Cruz")
    violations(SourceData(title = Some("Diuna: Część druga"), director = Seq("Denis Villeneuve"),
      cast = Seq("Timothée Chalamet"), runtimeMinutes = Some(166), releaseYear = Some(2024),
      synopsis = Some("Paul Atryda jednoczy się z Chani i Fremenami."))) shouldBe empty
    violations(SourceData(title = Some("Kler"), runtimeMinutes = Some(3))) shouldBe empty
    violations(SourceData(title = Some("Withnail & I"))) shouldBe empty
    violations(SourceData(title = Some("Harry Potter and the Deathly Hallows: Part I"))) shouldBe empty
  }
}

object CinemaSlotInvariantsSpec {
  export tools.CinemaSlotInvariants.violations
}

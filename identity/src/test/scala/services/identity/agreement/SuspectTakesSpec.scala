package services.identity.agreement

import services.identity.{FilmTable, ForwardingIdentityLookups, NoFilmLookups, PagedLookups}
import services.identity.measures.Resolution
import services.identity.vocabulary.{Answer, DetailFacts}
import services.identity.measures.{Listing, ResolverDecision}
import services.identity.measures.Film
import services.identity.vocabulary.{CatalogueId, CatalogueSources}
import models.{Cinema, Helios, KinoApollo, KinoMuza, Multikino, Rialto, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.agreement.SuspectTakes.{Billings, Signal, Take}
import ratchets.testsupport.ThePoint.thePoint

/** The suspect-take signals ([[SuspectTakes]]) on the wrong takes a capture surfaced on 2026-10-12, and on the right
 *  takes beside them that bill the same shapes. */
class SuspectTakesSpec extends AnyFlatSpec with Matchers {
  import FilmTable.listing

  private val Year = 2026
  private def film(title: String, year: Int, runtime: Option[Int] = None, directors: Seq[String] = Nil) =
    Film(title, year = Some(year), runtime = runtime, directors = Some(directors))
  private def take(l: Listing, f: Film, basis: ResolverDecision.Basis = ResolverDecision.Basis.OwnMatch,
                   tmdb: Int = 1, explanation: Seq[String] = Nil) =
    Take(l, s"tmdb:$tmdb", Some(TmdbId(tmdb)), f, ResolverDecision(Seq(l.key), Some(TmdbId(tmdb)), 0.9, basis, explanation)())
  private def signals(t: Take, billings: Billings = Billings.None): Set[Signal] = SuspectTakes.of(t, Year, billings).map(_.signal).toSet
  /** A corpus of `takes`. */
  private def corpus(takes: Take*): Billings = Billings.of(takes.map(_.listing), takes)
  private def billed(venue: Cinema, title: String, tmdb: Int, year: Int) = take(listing(venue, title), film(title, year), tmdb = tmdb)

  "the suspected takes" should "hold each take's suspicions, a take billed as another's the same ones" in {
    val (fragment, fine) = (take(listing(KinoMuza, "AKW: Powoli"), film("The Proposal", 2009)), take(listing(Helios, "Hamnet"), film("Hamnet", 2025)))
    val twin             = take(listing(Rialto, "AKW: Powoli"), film("The Proposal", 2009))
    val suspected        = SuspectTakes.suspected(Seq(fragment, fine, twin), Year, Billings.None)
    thePoint {
      (suspected.map(_._1), suspected.map(_._2.map(_.signal).contains(Signal.Fragment))) shouldBe ((Seq(fragment, fine, twin), Seq(true, false, true)))
    }
  }

  "a fragment" should "be an older film whose title is a piece of the billing beside another work's words" in {
    signals(take(listing(KinoMuza, "Giorgia Fumo - OUT OF OFFICE"), film("Out of Office", 2022))) should contain(Signal.Fragment)
    signals(take(listing(KinoMuza, "The Tea Alchemist - World Premiere + Q&A"), film("World Premiere", 1941))) should contain(Signal.Fragment)
    signals(take(listing(KinoMuza, "Jan Logemann LIVE: Herr Logemann hebt ab! -AUSVERKAUFT!-"), film("Ausverkauft!", 1999))) should
      contain(Signal.Fragment)
    // "A" is no event word: a tribute show's subtitle beside the 1992 film it shares a title with (convergence 38687290714, UK)
    signals(take(listing(KinoMuza, "Straight Talk: A Tribute to Dolly Parton"), film("Straight Talk", 1992))) should contain(Signal.Fragment)
    // a double bill names neither of its works alone
    signals(take(listing(KinoMuza, "The Gruffalo + The Gruffalo's Child"), film("The Gruffalo", 2009))) should contain(Signal.Fragment)
  }

  it should "be a film none of whose title's words the billing bills" in {
    signals(take(listing(KinoMuza, "AKW: Powoli"), film("The Proposal", 2009))) should contain(Signal.Fragment)
    // a respelling shares a word, a stage relay's record titles the house's words: the title relation's to weigh
    signals(take(listing(KinoMuza, "NT Live: Hayfever"), film("National Theatre Live: Hay Fever", 2027))) shouldNot contain(Signal.Fragment)
    signals(take(listing(KinoMuza, "OPERA-MANON"), film("The Metropolitan Opera 2026/27: Manon", 2026))) shouldNot contain(Signal.Fragment)
  }

  it should "not be a current release, nor a film billed beside its programme's banner, an event, a format, its director or its other titles" in {
    signals(take(listing(KinoMuza, "HAMNET - Halte dein Herz offen"), film("Hamnet", 2025))) shouldNot contain(Signal.Fragment)
    val banner = corpus(billed(KinoMuza, "Akademia Kina Polskiego: Psy", 1, 1992), billed(KinoMuza, "Akademia Kina Polskiego: Krzyżacy", 2, 1960))
    thePoint {
      signals(take(listing(KinoMuza, "Akademia Kina Polskiego: Psy"), film("Psy", 1992)), banner) shouldNot contain(Signal.Fragment)
      signals(take(listing(KinoMuza, "Nigdy w życiu! + spotkanie z reżyserką"), film("Nigdy w życiu!", 2004))) shouldNot contain(Signal.Fragment)
      // a talk's whole phrase in a piece of its own words, "Q&A" — its letters no event words (convergence 38687290714, DE)
      signals(take(listing(KinoMuza, "SPECIAL: RASENDES GRÜN MIT PFERDEN (Anschließendes Q&A mit Regisseurin Ute Aurand)"),
        film("Rasendes Grün mit Pferden", 2021))) shouldNot contain(Signal.Fragment)
      signals(take(listing(KinoMuza, "Lalka 2D NAPISY"), film("Lalka", 1968))) shouldNot contain(Signal.Fragment)
      signals(take(listing(KinoMuza, "Konwicki: Salto"), film("Salto", 1965, directors = Seq("Tadeusz Konwicki")))) shouldNot contain(Signal.Fragment)
      signals(take(listing(KinoMuza, "Clockwork Orange - Uhrwerk Orange"), film("Uhrwerk Orange", 1971).copy(originalTitle = Some("A Clockwork Orange")))) shouldNot
        contain(Signal.Fragment)
    }
  }

  "an era mismatch" should "be an old film whose title other billings take as a film of today, nothing billing it as old" in {
    val michael = corpus(billed(Helios, "Michael", 2, 2026), billed(Multikino, "Michael", 2, 2026))
    signals(take(listing(KinoMuza, "Michael"), film("Michael", 1924)), michael) should contain(Signal.Era)
    // an old film alone is the venue's programme: a classic, a Christmas favourite
    signals(take(listing(KinoMuza, "Die Hard"), film("Die Hard", 1988)), corpus(billed(Helios, "Die Hard", 1, 1988))) shouldNot contain(Signal.Era)
  }

  it should "be a film newer than the year the listing states, or older than it unless billed as a classic" in {
    signals(take(listing(KinoMuza, "Nosferatu", year = Some(1922)), film("Nosferatu", 2024))) should contain(Signal.Era)
    signals(take(listing(KinoMuza, "Lalka", year = Some(2026)), film("Lalka", 1968))) should contain(Signal.Era)
    signals(take(listing(KinoMuza, "Diabły | KLASYKA", year = Some(2026)), film("Diabły", 1971))) shouldNot contain(Signal.Era)
    // a festival's or a print's year beside the release's
    signals(take(listing(KinoMuza, "Podglądacz", year = Some(1957)), film("Podglądacz", 1960))) shouldNot contain(Signal.Era)
  }

  it should "not be an old film billed as one: silent, a classic, an anniversary, a re-release, its director" in {
    val newer = corpus(billed(Helios, "Nosferatu", 2, 2024), billed(Helios, "Quo vadis?", 3, 2001), billed(Helios, "Auta", 4, 2006),
      billed(Helios, "Salto", 5, 2020), billed(Helios, "Harry Angel", 6, 2026))
    signals(take(listing(KinoMuza, "Nosferatu"), film("Nosferatu", 1922)), newer) should contain(Signal.Era)
    signals(take(listing(KinoMuza, "Stummfilm mit Live-Musik: Nosferatu"), film("Nosferatu", 1922)), newer) shouldNot contain(Signal.Era)
    signals(take(listing(KinoMuza, "Dni Kina Niemego - Quo vadis?"), film("Quo Vadis?", 1913)), newer) shouldNot contain(Signal.Era)
    signals(take(listing(KinoMuza, "Auta - 20th anniversary"), film("Auta", 1960)), newer) shouldNot contain(Signal.Era)
    signals(take(listing(KinoMuza, "Konwicki Salto"), film("Salto", 1965, directors = Seq("Tadeusz Konwicki"))), newer) shouldNot contain(Signal.Era)
    signals(take(listing(KinoMuza, "Harry Angel"), film("Harry Angel", 1987).copy(releases = Some("PL2026-"))), newer) shouldNot contain(Signal.Era)
    // ...but a word of the film's own title bills it as nothing: "Rewind" taken for the 1971 namesake of a 2026 film
    signals(take(listing(KinoMuza, "Rewind"), film("Rewind", 1971)), corpus(billed(Helios, "Rewind", 2, 2026))) should contain(Signal.Era)
  }

  "a runtime mismatch" should "be a film far longer than the listing runs, or a short taken for a feature or a title widely billed" in {
    signals(take(listing(KinoMuza, "Herr der Ringe", runtime = Some(263)), film("Herr der Ringe", 2025, runtime = Some(14)))) should contain(Signal.Runtime)
    val short = film("Herr der Ringe", 2025, runtime = Some(14))
    val wide  = corpus(Seq(KinoMuza, Helios, Multikino, Rialto).map(venue => take(listing(venue, "Herr der Ringe - Rückkehr des Königs (ext.)"), short, tmdb = 9))*)
    thePoint {
      signals(take(listing(KinoApollo, "Herr der Ringe - Rückkehr des Königs (ext.)"), short), wide) should contain(Signal.Runtime)
      signals(take(listing(KinoApollo, "Herr der Ringe - Rückkehr des Königs (ext.)"), short)) shouldNot contain(Signal.Runtime)
      signals(take(listing(KinoMuza, "Dune", runtime = Some(90)), film("Dune", 2021, runtime = Some(155)))) should contain(Signal.Runtime)
      // a listing running longer than the film is the venue's slot: the film with its wine, its Q&A, its adverts
      signals(take(listing(KinoMuza, "Psycho with wine", runtime = Some(170)), film("Psycho", 1960, runtime = Some(109)))) shouldNot contain(Signal.Runtime)
      signals(take(listing(KinoMuza, "Dune", runtime = Some(155)), film("Dune", 2021, runtime = Some(90)))) shouldNot contain(Signal.Runtime)
      signals(take(listing(KinoMuza, "Dune", runtime = Some(155)), film("Dune", 1984, runtime = Some(137)))) shouldNot contain(Signal.Runtime)
      // a venue billing a short states the programme's time, not the film's
      signals(take(listing(KinoMuza, "World Champion", runtime = Some(36)), film("World Champion", 2021, runtime = Some(110)))) shouldNot contain(Signal.Runtime)
    }
  }

  "a sequel mismatch" should "be a billing numbering another instalment, never a relay numbering its season" in {
    signals(take(listing(KinoMuza, "Begegnungen der Seele 2"), film("Begegnungen der Seele", 2024))) should contain(Signal.Sequel)
    // a closing Roman numeral numbers it alone, and so does a digit inside a word
    signals(take(listing(KinoMuza, "Begegnungen der Seele II"), film("Begegnungen der Seele", 2024))) should contain(Signal.Sequel)
    signals(take(listing(KinoMuza, "Begegnungen der Seele2"), film("Begegnungen der Seele", 2024))) should contain(Signal.Sequel)
    signals(take(listing(KinoMuza, "Zwierzogród 2"), film("Zwierzogród 2", 2025))) shouldNot contain(Signal.Sequel)
    signals(take(listing(KinoMuza, "RBO: Cosi fan Tutte 27"), film("Royal Ballet & Opera 2026/27: Così fan tutte", 2027))) shouldNot contain(Signal.Sequel)
  }

  "the feed's own id" should "suspect a take on the stage's weaker evidence of another film than the feed links" in {
    val linked = listing(KinoMuza, "Michael").copy(catalogueIds = Seq(CatalogueId(CatalogueSources.Cineamo, "9695m")))
    signals(take(linked, film("Michael", 2026), ResolverDecision.Basis.Agreed, tmdb = 1)) should contain(Signal.FeedId)
    signals(take(linked, film("Michael", 2026), ResolverDecision.Basis.Agreed, tmdb = 9695)) shouldNot contain(Signal.FeedId)
    // the model's own take overrules a link on its evidence (FeedLink)
    signals(take(linked, film("Michael", 2026), tmdb = 1)) shouldNot contain(Signal.FeedId)
  }

  "the route" should "suspect a take a fill rule alone made" in {
    val filled = take(listing(KinoMuza, "Lalka"), film("Lalka", 2026), ResolverDecision.Basis.Filled,
      explanation = Seq("filled by venues.current: 'Lalka (2026)' tmdb:1 — guards passed: …"))
    SuspectTakes.of(filled, Year, Billings.None).filter(_.signal == Signal.WeakRoute).map(_.why) shouldBe Seq("filled by venues.current")
    signals(take(listing(KinoMuza, "Lalka"), film("Lalka", 2026))) shouldBe empty
  }

  "a take" should "be every listing of a decision with a film, its record, or a fallback's title and year" in {
    val a = listing(KinoMuza, "Lalka"); val b = listing(KinoMuza, "Lalka 2D")
    val took = ResolverDecision(Seq(a.key, b.key), Some(TmdbId(7)), 0.9, ResolverDecision.Basis.OwnMatch, Nil)()
    val fell = ResolverDecision(Seq(listing(KinoMuza, "Inna").key), None, 0.9, ResolverDecision.Basis.BelowThreshold, Nil,
      fallback = Some(ResolverDecision.Fallback("imdb", "tt0064570", 0.9, Some("Lalka"), Some(1968))))()
    val none = ResolverDecision(Seq(listing(KinoMuza, "Nic").key), None, 0.9, ResolverDecision.Basis.NoCandidate, Nil)()
    val byKey = Seq(a, b, listing(KinoMuza, "Inna"), listing(KinoMuza, "Nic")).map(l => l.key -> l).toMap
    val takes = SuspectTakes.takes(Seq(took, fell, none), byKey.get, id => Option.when(id == TmdbId(7))(film("Lalka", 2026)))
    takes.map(t => (t.listing.rawTitle, t.film, t.record.year)) shouldBe Seq(("Lalka", "tmdb:7", Some(2026)), ("Lalka 2D", "tmdb:7", Some(2026)),
      ("Inna", "imdb:tt0064570", Some(1968)))
  }

  // ── what each suspicion says, and where each signal's thresholds stand ─────────────────────

  private def whys(t: Take, billings: Billings = Billings.None): Seq[String] = SuspectTakes.of(t, Year, billings).map(_.why)
  private def fragmentOf(billing: String, f: Film, billings: Billings = Billings.None) = {
    val l = listing(KinoMuza, billing)
    SuspectTakes.fragment(l, SuspectTakes.Piece.of(billing), f, Year, billings)
  }

  "a suspicion" should "render its signal's label before its why" in {
    SuspectTakes.Suspicion(Signal.Era, "x").render shouldBe "era: x"
  }

  "a fallback take" should "hold an empty title when its source names none" in {
    val l = listing(KinoMuza, "Inna")
    val fell = ResolverDecision(Seq(l.key), None, 0.9, ResolverDecision.Basis.BelowThreshold, Nil,
      fallback = Some(ResolverDecision.Fallback("imdb", "tt1", 0.9, None, None)))()
    SuspectTakes.takes(Seq(fell), Map(l.key -> l).get, _ => None).map(t => (t.record.title, t.record.year)) shouldBe Seq(("", None))
  }

  "a corpus" should "read each listing as its venue's page states it, where the venue has one" in {
    val l = listing(KinoMuza, "Lalka")
    val decision = ResolverDecision(Seq(l.key), Some(TmdbId(7)), 0.9, ResolverDecision.Basis.OwnMatch, Nil)()
    val resolution = Resolution(Seq(decision), 0, Map.empty, Nil, Nil, 0, 0, 0, 0, 0, Map(TmdbId(7) -> film("Lalka", 1968)))
    val paged = PagedLookups.stating(NoFilmLookups)(_ => Some(DetailFacts(Some(1968), Seq("Has"), None, None)))
    SuspectTakes.corpus(resolution, Seq(l), paged, _ => None).takes.map(_.listing.year) shouldBe Seq(Some(1968))
    SuspectTakes.corpus(resolution, Seq(l), NoFilmLookups, _ => None).takes.map(_.listing.year) shouldBe Seq(None)
    // …and no page is read for a venue that has none, whatever its lookups would answer
    val pageless = new ForwardingIdentityLookups(NoFilmLookups) {
      override def hasDetail(l: services.identity.measures.Listing): Boolean = false
      override def detail(l: services.identity.measures.Listing): Answer[Option[DetailFacts]] = Answer.Known(Some(DetailFacts(Some(1968), Seq("Has"), None, None)))
    }
    SuspectTakes.corpus(resolution, Seq(l), pageless, _ => None).takes.map(_.listing.year) shouldBe Seq(None)
  }

  "a piece" should "key its words with a space between" in {
    SuspectTakes.Piece.of("Zork Quux").map(_.key) shouldBe Seq("zork quux")
  }

  private def banner(billing: String, billings: Billings) = billings.banner(SuspectTakes.Piece.of(billing).head)
  private def billedAs(films: Seq[(String, Int)]): Billings = {
    val takes = films.zipWithIndex.map { case ((title, year), i) => take(listing(Helios, title), film("F", year), tmdb = i + 1) }
    Billings.of(takes.map(_.listing), takes)
  }

  "a banner" should "be a piece billed beside films in two works, unless every word of it is a decoration" in {
    val mixed = billedAs(Seq("Zork Festival: Alpha" -> 2000, "Zork Festival: Beta" -> 2001))
    banner("Zork Festival", mixed) shouldBe true
    banner("Festival", billedAs(Seq("Festival: Alpha" -> 2000, "Festival: Beta" -> 2001))) shouldBe false
    banner("Ab12", billedAs(Seq("Ab12: Alpha" -> 2000, "Ab12: Beta" -> 2001))) shouldBe false
  }

  it should "need a billing of several pieces, beside a film" in {
    banner("Gamma", billedAs(Seq("Gamma" -> 2000, "Gamma" -> 2001))) shouldBe false
    val unfilmed = Billings.of(Seq(listing(Helios, "Delta: Epsilon"), listing(Rialto, "Eta: Epsilon")))
    banner("Epsilon", unfilmed) shouldBe false
    banner("Iota", billedAs(Seq("Theta: Iota: Kappa" -> 2000, "Lambda: Iota: Mu" -> 2001))) shouldBe true
    banner("Iota", billedAs(Seq("Theta: Iota: Kappa" -> 2000, "Lambda: Iota: Mu" -> 2001, "Nu: Iota: Xi" -> 2002))) shouldBe true
  }

  "the words billed widely" should "be those of at least three works" in {
    def widely(n: Int) = billedAs((1 to n).map(i => s"Zork Title$i" -> (2000 + i))).widely("zork")
    Seq(widely(2), widely(3), widely(4)) shouldBe Seq(false, true, true)
  }

  "the venues billing a title" should "tell apart titles whose words only join alike" in {
    val a = listing(Helios, "ab cde"); val b = listing(Rialto, "abc de")
    val billings = Billings.of(Seq(a, b))
    Seq(billings.venuesBilling(a), billings.venuesBilling(b)) shouldBe Seq(1, 1)
  }

  "the newest film taken for a title" should "be the newest of those the title was taken as" in {
    val takes = Seq(take(listing(Helios, "Nova"), film("Nova", 2000), tmdb = 1), take(listing(Rialto, "Nova"), film("Nova", 2020), tmdb = 2),
      take(listing(KinoMuza, "Nova"), film("Nova", 2010), tmdb = 3))
    Billings.of(takes.map(_.listing), takes).newestTaken(takes.head.listing) shouldBe Some(2020)
  }

  "a fragment" should "say why: the several works billed, or the title found nowhere in the billing" in {
    whys(take(listing(KinoMuza, "The Gruffalo + The Gruffalo's Child"), film("The Gruffalo", 2009))) should contain(
      "the billing bills several works beside 'The Gruffalo'")
    whys(take(listing(KinoMuza, "AKW: Powoli"), film("The Proposal", 2009))) should contain("no title of 'The Proposal' is in the billing")
  }

  it should "weigh the words of three letters, and not those shorter, of a billing no title of the film names" in {
    // "johnny" is a word of the film's title, though no three-letter one
    fragmentOf("Abc Johnny", film("Johnny English", 2025)) shouldBe None
    fragmentOf("Ab", film("Cdefg", 2025)) shouldBe None
    fragmentOf("Abc", film("Cdefg", 2025)).map(_.why) shouldBe Some("no title of 'Cdefg' is in the billing")
  }

  it should "need one title of the film in a Latin script" in {
    val mixed = film("Cdefg", 2025).copy(alternativeTitles = Seq("東京物語"))
    fragmentOf("Hijkl", mixed).map(_.why) shouldBe Some("no title of 'Cdefg' is in the billing")
  }

  it should "leave a film of an unknown year, or of next year, to the title relation" in {
    val noYear = Film("Out of Office", directors = Some(Nil))
    fragmentOf("Giorgia Fumo - OUT OF OFFICE", noYear) shouldBe None
    fragmentOf("Giorgia Fumo - OUT OF OFFICE", film("Out of Office", Year + 1)) shouldBe None
  }

  it should "name the words billed around an older film's title, beside it and within its piece" in {
    val old = film("Gamma", 1950)
    fragmentOf("Alpha Beta : Gamma : Delta Eps", old).map(_.why) shouldBe
      Some("'Gamma' is 1 of the billing's words; 'alpha beta delta eps' is no banner or decoration")
    fragmentOf("Alpha Gamma Beta", old).map(_.why) shouldBe Some("'Gamma' is 1 of the billing's words; 'alpha beta' is no banner or decoration")
    fragmentOf("Alpha Gamma", old) shouldBe None
    fragmentOf("Alpha : Gamma", old) shouldBe None
    fragmentOf("Alpha Beta Gamma Delta", film("Gamma Delta", 1950)) shouldBe None
    fragmentOf("Alpha Beta Gamma", old).map(_.why) shouldBe Some("'Gamma' is 1 of the billing's words; 'alpha beta' is no banner or decoration")
    fragmentOf("Zork Quux Remastered : Gamma", old) shouldBe None
  }

  "an era" should "say why, and weigh the slack of a stated year" in {
    val stated = take(listing(KinoMuza, "Nosferatu", year = Some(1922)), film("Nosferatu", 2024))
    whys(stated) should contain("the listing states 1922, the film is from 2024")
    signals(take(listing(KinoMuza, "Nosferatu", year = Some(2003)), film("Nosferatu", 2000))) shouldNot contain(Signal.Era)
    signals(take(listing(KinoMuza, "Nosferatu", year = Some(2004)), film("Nosferatu", 2000))) should contain(Signal.Era)
  }

  it should "excuse an older film billed as a classic only where the film is no newer than the stated year" in {
    signals(take(listing(KinoMuza, "Podglądacz KLASYKA", year = Some(1950)), film("Podglądacz", 1960))) should contain(Signal.Era)
  }

  it should "name an old film's namesake: the screening's gap and the newest film its title was taken as" in {
    val newest = corpus(billed(Helios, "Rewind", 2, 2026))
    whys(take(listing(KinoMuza, "Rewind"), film("Rewind", 1971)), newest) should contain(
      "the film is from 1971, 55 years before the screening, nothing bills an old film, and the title's other billings take a film from 2026")
  }

  it should "weigh the thirty years, and a re-release the year before the screening" in {
    def era(filmYear: Int, newestYear: Int, releases: Option[String] = None) =
      signals(take(listing(KinoMuza, "Rewind"), film("Rewind", filmYear).copy(releases = releases)), corpus(billed(Helios, "Rewind", 2, newestYear)))
    era(1990, 2020) should contain(Signal.Era)
    era(1990, 2019) shouldNot contain(Signal.Era)
    era(1996, 2026) shouldNot contain(Signal.Era)
    era(1995, 2026) should contain(Signal.Era)
    era(1971, 2026, Some("PL2025-")) shouldNot contain(Signal.Era)
    era(1971, 2026, Some("PL2024-")) should contain(Signal.Era)
    era(1971, 2026, Some("PL2024-PL2026-")) shouldNot contain(Signal.Era)
  }

  it should "not read a film's director, nor a listing's own, as no billing of an old film unless they are named" in {
    val newest = corpus(billed(Helios, "Psycho", 2, 2026))
    signals(take(listing(KinoMuza, "Psycho", director = Some("Alfred Hitchcock")), film("Psycho", 1960, directors = Seq("Alfred Hitchcock"))), newest) shouldNot
      contain(Signal.Era)
    signals(take(listing(KinoMuza, "Psycho"), film("Psycho", 1960, directors = Seq("!"))), newest) should contain(Signal.Era)
    signals(take(listing(KinoMuza, "Psycho"), film("Psycho", 1960, directors = Seq("Alfred Hitchcock"))), newest) should contain(Signal.Era)
  }

  "a runtime mismatch" should "say why" in {
    val dune = take(listing(KinoMuza, "Dune", runtime = Some(90)), film("Dune", 2021, runtime = Some(155)))
    whys(dune) should contain("the listing runs 90 minutes, the film 155")
    val cuts = film("Dune", 2021, runtime = Some(155)).copy(alternativeRuntimes = Seq(190))
    whys(take(listing(KinoMuza, "Dune", runtime = Some(90)), cuts)) should contain("the listing runs 90 minutes, the film 155/190")
    whys(take(listing(KinoMuza, "Herr der Ringe", runtime = Some(263)), film("Herr der Ringe", 2025, runtime = Some(14)))) should contain(
      "a 14-minute short taken for a listing running 263 minutes")
  }

  it should "weigh a listing as long as the venue's slot, the forty minutes of a short, and the thirty minutes or share it is short by" in {
    def runtime(stated: Int, filmRuntime: Int) = SuspectTakes.of(take(listing(KinoMuza, "Dune", runtime = Some(stated)), film("Dune", 2021, runtime = Some(filmRuntime))),
      Year, Billings.None).map(_.signal)
    runtime(40, 200) shouldBe Nil
    runtime(100, 130) shouldBe Seq(Signal.Runtime)
    runtime(100, 129) shouldBe Nil
    runtime(150, 190) shouldBe Nil
    runtime(150, 195) shouldBe Seq(Signal.Runtime)
  }

  it should "need every cut of the film to run that much longer than the listing" in {
    val cuts = film("Dune", 2021, runtime = Some(160)).copy(alternativeRuntimes = Seq(100))
    signals(take(listing(KinoMuza, "Dune", runtime = Some(100)), cuts)) shouldNot contain(Signal.Runtime)
  }

  it should "suspect a short with no stated running time that three venues bill, no feature, and fewer" in {
    def venuesBilling(n: Int, runtime: Int) = {
      val takes = Seq(Helios, Rialto, KinoMuza, KinoApollo, Multikino).take(n).map(v =>
        take(listing(v, "Kurz"), film("Kurz", 2025, runtime = Some(runtime)), tmdb = 1))
      SuspectTakes.of(takes.head, Year, Billings.of(takes.map(_.listing), takes))
    }
    venuesBilling(3, 14).map(_.why) shouldBe Seq("a 14-minute short taken for a title 3 venues bill")
    venuesBilling(2, 14) shouldBe Nil
    venuesBilling(3, 120) shouldBe Nil
  }

  "a sequel mismatch" should "say why, and read a billing of several pieces by the one that numbers" in {
    whys(take(listing(KinoMuza, "Begegnungen der Seele 2"), film("Begegnungen der Seele", 2024))) should contain(
      "the billing numbers another instalment than 'Begegnungen der Seele'")
    signals(take(listing(KinoMuza, "Begegnungen der Seele 2 : Zork"), film("Begegnungen der Seele", 2024))) should contain(Signal.Sequel)
  }

  "the feed's own id" should "say which feed links the listing to which film" in {
    val linked = listing(KinoMuza, "Michael").copy(catalogueIds = Seq(CatalogueId(CatalogueSources.Cineamo, "9695m")))
    whys(take(linked, film("Michael", 2026), ResolverDecision.Basis.Agreed, tmdb = 1)).filter(_.contains("links")) shouldBe
      Seq(s"${CatalogueSources.Cineamo} links the listing to tmdb:9695")
  }

  "the route" should "say a fill rule alone took it where the decision explains nothing" in {
    SuspectTakes.route(ResolverDecision(Seq(listing(KinoMuza, "Lalka").key), Some(TmdbId(1)), 0.9, ResolverDecision.Basis.Filled, Nil)()).map(_.why) shouldBe
      Some("a fill rule alone took it")
  }

  "a fragment's other words" should "be counted beside the film's title, wherever the billing puts them" in {
    val office = film("Office", 1990)
    val alpha  = film("Alpha Beta Gamma", 1990)
    // three own words ahead of the title in its piece: more than the two a lone piece needs
    fragmentOf("Wisniewski Kowalczyk Zielinski Office", office) should not be empty
    // a piece right after the title's run, and one further on
    fragmentOf("Alpha Beta Gamma - Wisniewski Kowalczyk", alpha) should not be empty
    fragmentOf("Alpha Beta Gamma - Wisniewski - Kowalczyk Zielinski", alpha) should not be empty
    // pieces before the title's run, the last of them ending where it starts
    thePoint {
      fragmentOf("Wisniewski Kowalczyk - Zielinski - Alpha Beta Gamma", alpha) should not be empty
    }
  }

  it should "be none for a current release, whose title shares a word with the billing" in {
    fragmentOf("Johnny Depp Live", film("Johnny English", Year - 1)) shouldBe None
  }
}

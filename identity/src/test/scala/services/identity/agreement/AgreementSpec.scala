package services.identity.agreement

import services.identity.{FilmTable, IdentityCalibration, NoFilmLookups}
import services.identity.measures.{Listing, ListingShape}
import services.identity.measures.Film
import services.identity.vocabulary.{Answer, CatalogueId, CatalogueSources, VenueNames, VoterFamily}
import models.KinoMuza
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer
import ratchets.testsupport.ThePoint.thePoint

/** A cluster TMDB matched to nothing is identified by the film ≥3 film-database families each identify on their own —
 *  never when a family names another film, the title does not name it, or the listing bills several works. */
class AgreementSpec extends AnyFlatSpec with Matchers {
  private val normalizer = SingleCountryNormalizer.titleNormalizer
  import FilmTable.listing

  private def film(title: String, year: Int, director: String, runtime: Int = 100) =
    Film(title, None, Nil, Some(year), Some(runtime), Some(Seq(director)), None, None)
  private val klondike2022 = film("Klondike", 2022, "Maryna Er Gorbach", 100)
  private val klondike1932 = film("Klondike", 1932, "Phil Rosen", 68)

  private def picks(listings: Seq[Listing], families: Seq[FamilyAnswers]): Seq[FamilyVerdict] =
    families.flatMap(answers => new FamilyIdentification(normalizer, IdentityCalibration.resolver).verdict(listings, FamilyResolveKeys.Source(answers, NoFilmLookups)).answered)

  "Three families each identifying the listing" should "agree on the film, by cross-id or by its facts" in {
    val bare = Seq(listing(KinoMuza, "Klondike", year = Some(2022)))
    val families = Seq(
      new HeldFamilyAnswers(VoterFamily.Imdb, Map("tt16315948" -> SourceRecord(klondike2022, Map("imdb" -> "tt16315948")))),
      new HeldFamilyAnswers(VoterFamily.Wiki, Map("Q110000001" -> SourceRecord(klondike2022, Map("imdb" -> "tt16315948")))),
      new HeldFamilyAnswers(VoterFamily.Filmweb, Map("880000" -> SourceRecord(klondike2022.copy(title = "Klondike", runtime = Some(101))))))
    val agreed = Agreement.agreed(bare, picks(bare, families))
    agreed.map(_.families) shouldBe Some(Set(VoterFamily.Imdb, VoterFamily.Wiki, VoterFamily.Filmweb))
    agreed.flatMap(_.crossId("imdb")) shouldBe Some("tt16315948")
  }

  it should "not take the model's vote for takers that date and credit nothing when it names another id" in {
    // UK Empire Theatre Halstead "Romeo and Juliet" (capture identity-unmatched): Wikidata takes Shakespeare's play
    // (Q83186: undated, uncredited, IMDb tt2428892), the model votes Zeffirelli's 1968 film (tt0063518) — joined by the
    // title alone, the two agreed on the 1968 film for the Royal Ballet's 170-minute relay of the ballet
    val play = SourceRecord(Film("Romeo and Juliet", None, Nil, None, None, None, None, None), Map("imdb" -> "tt2428892", "wikidata" -> "Q83186"))
    val zeff = SourceRecord(film("Romeo and Juliet", 1968, "Franco Zeffirelli", 138), Map("imdb" -> "tt0063518", "tmdb" -> "6003"))
    SameFilm.joins(Seq(play), zeff) shouldBe true
    SameFilm.votesAnotherEntry(Seq(play), zeff) shouldBe true
    SameFilm.votesAnotherEntry(Seq(play), zeff.copy(crossIds = Map("imdb" -> "tt2428892"))) shouldBe false
    SameFilm.votesAnotherEntry(Seq(play), zeff.copy(crossIds = Map("filmweb" -> "1"))) shouldBe false
    // a dated taker holds the film by its facts: UK "NFTS Collective Visions of Pleasure: I.K.U" (Wikidata's 2001 film)
    val iku = SourceRecord(film("I.K.U.", 2001, "Shu Lea Cheang", 74), Map("imdb" -> "tt0255233", "tmdb" -> "37982"))
    SameFilm.votesAnotherEntry(Seq(iku), SourceRecord(Film("IKÚ", None, Nil, None, None, None, None, None), Map("tmdb" -> "1192255"))) shouldBe false
    // and so does one beside a bare pick: UK "Thanks for coming FFFL" (Wikidata's bare tt36481185, IMDb's 2026 Cavalier)
    val cavalier = SourceRecord(film("Thanks for Coming", 2026, "Alain Cavalier", 86), Map("imdb" -> "tt41829928"))
    val bareWiki = SourceRecord(Film("Thanks for Coming", None, Nil, None, None, None, None, None), Map("imdb" -> "tt36481185"))
    SameFilm.votesAnotherEntry(Seq(cavalier, bareWiki), cavalier.copy(crossIds = Map("imdb" -> "tt41829928", "tmdb" -> "1670563"))) shouldBe false
    // a site's id Wikidata spells in a space of its own is no other entry (UK "Imamura: Black Rain": RT "22294" in
    // Wikidata, "1035681-black_rain" on RT, one film)
    val bareImamura = SourceRecord(Film("Black Rain", None, Nil, None, None, None, None, None), Map("rt" -> "22294"))
    thePoint {
      SameFilm.votesAnotherEntry(Seq(bareImamura), SourceRecord(film("Black Rain", 1989, "Shohei Imamura", 123), Map("rt" -> "1035681-black_rain"))) shouldBe false
    }
  }

  it should "agree on nothing when another family names another film, or only two agree" in {
    val bare = Seq(listing(KinoMuza, "Klondike"))
    val three = Seq(
      new HeldFamilyAnswers(VoterFamily.Imdb, Map("tt16315948" -> SourceRecord(klondike2022, Map("imdb" -> "tt16315948")))),
      new HeldFamilyAnswers(VoterFamily.Wiki, Map("Q1" -> SourceRecord(klondike2022, Map("imdb" -> "tt16315948")))),
      new HeldFamilyAnswers(VoterFamily.Filmweb, Map("880000" -> SourceRecord(klondike2022))))
    val other = new HeldFamilyAnswers(VoterFamily.RottenTomatoes, Map("klondike_1932" -> SourceRecord(klondike1932)))
    Agreement.agreed(bare, picks(bare, three :+ other)) shouldBe None
    Agreement.agreed(bare, picks(bare, three.take(2))) shouldBe None
  }

  it should "agree on nothing for a title that does not name the film, or a listing billing several works" in {
    val records = (family: VoterFamily) => new HeldFamilyAnswers(family, Map("1" -> SourceRecord(film("Znachor", 1937, "Michał Waszyński"))))
    val all     = Seq(VoterFamily.Imdb, VoterFamily.Wiki, VoterFamily.Filmweb).map(records)
    val series  = listing(KinoMuza, "Akademia Polskiego Filmu: Kino żydowskie w Polsce")
    Agreement.agreed(Seq(series), all.map(f => FamilyTook(FamilyPick(f.family, "1", SourceRecord(film("Znachor", 1937, "Michał Waszyński")))))) shouldBe None
    val bill = listing(KinoMuza, "Znachor + Pan Tadeusz")
    thePoint {
      ListingShape.billsSeveral(bill) shouldBe true
      // an event a "+" joins to the film is no second work: PL "11. UFF - Gala otwarcia + Demony", a discussion after a screening
      ListingShape.billsSeveral(listing(KinoMuza, "11. UFF - Gala otwarcia + Demony")) shouldBe false
      ListingShape.billsSeveral(listing(KinoMuza, "Pasażerka - premiera książki, pokaz filmu + dyskusja")) shouldBe false
      ListingShape.billsSeveral(listing(KinoMuza, "Toddler Club: Zog + The Snail & the Whale")) shouldBe true
      ListingShape.billsSeveral(listing(KinoMuza, "MOBILE SUIT GUNDAM HATHAWAY DOUBLE BILL")) shouldBe true
      Agreement.agreed(Seq(bill), all.map(f => FamilyTook(FamilyPick(f.family, "1", SourceRecord(film("Znachor", 1937, "Michał Waszyński")))))) shouldBe None
    }
  }

  it should "join a family to the agreement through any agreeing family's record, not only the first family's" in {
    // DE "Fantasy" (fixture identity-unmatched): Filmweb credits "Kukla", IMDb "Kukla Kesherovic" — a clash on their own;
    // Wikidata's record credits "Kukla" too and links IMDb's id, so the three name one film
    val imdb    = SourceRecord(film("Fantasy", 2025, "Kukla Kesherovic", 98), Map("imdb" -> "tt36112899"))
    val wiki    = SourceRecord(film("Fantasy", 2025, "Kukla").copy(runtime = None), Map("imdb" -> "tt36112899", "wikidata" -> "Q135441923"))
    val filmweb = SourceRecord(film("Fantasy", 2025, "Kukla", 98))
    val bare    = Seq(listing(KinoMuza, "Fantasy", year = Some(2025)))
    val agreed  = Agreement.agreed(bare, Seq(FamilyTook(FamilyPick(VoterFamily.Imdb, "tt36112899", imdb)),
      FamilyTook(FamilyPick(VoterFamily.Wiki, "Q135441923", wiki)), FamilyTook(FamilyPick(VoterFamily.Filmweb, "10088643", filmweb))))
    agreed.map(_.families) shouldBe Some(Set(VoterFamily.Imdb, VoterFamily.Wiki, VoterFamily.Filmweb))
  }

  "A family taking another film" should "be outweighed only by a margin of the quorum, or not count when the title does not name its film" in {
    // DE "Command Performance" (fixture identity-unmatched): Wikidata and Filmweb take Lundgren's 2009 film, IMDb and RT
    // lean to it, Metacritic takes Roeg's "Performance"; US "A Night at the Opera"-style: a pick the title does not name
    val command = SourceRecord(film("Command Performance", 2009, "Dolph Lundgren", 89), Map("imdb" -> "tt1210801"))
    val roeg    = SourceRecord(film("Performance", 1970, "Nicolas Roeg", 105))
    val bare    = Seq(listing(KinoMuza, "Command Performance"))
    val took    = (family: VoterFamily, record: SourceRecord) => FamilyTook(FamilyPick(family, "1", record))
    val leaned  = (family: VoterFamily) => FamilyVerdict(family, None, Seq(command), leaning = Some(command))
    val five    = Seq(took(VoterFamily.Wiki, command), took(VoterFamily.Filmweb, command), leaned(VoterFamily.Imdb), leaned(VoterFamily.RottenTomatoes))
    Agreement.agreed(bare, five :+ took(VoterFamily.Metacritic, roeg)) should not be empty
    Agreement.agreed(bare, five.dropRight(1) :+ took(VoterFamily.Metacritic, roeg)) shouldBe None
    val oldMaid = SourceRecord(film("The Old Maid", 1939, "Edmund Goulding", 95))
    thePoint {
      Agreement.agreed(bare, Seq(took(VoterFamily.Wiki, command), took(VoterFamily.Filmweb, command), took(VoterFamily.Imdb, command),
        took(VoterFamily.Metacritic, oldMaid))) should not be empty
    }
  }

  "A family that weighed the film the others agree on and took none, leaning to another" should "turn the agreement down" in {
    // PL "Okładka „Tempo”" (fixture identity-unmatched): a Finnish stage piece at a mime festival; Filmweb, RT and
    // Wikidata take Styles' 2003 "Tempo" on the title alone, IMDb weighed it and leans to "Old" ("Tempo" in Brazil)
    val tempo   = film("Tempo", 2003, "Eric Styles")
    val old     = SourceRecord(film("Old", 2021, "M. Night Shyamalan"), Map("imdb" -> "tt10954652"))
    val dance   = Seq(listing(KinoMuza, "Okładka „Tempo”"))
    val takers  = Seq(VoterFamily.Filmweb, VoterFamily.RottenTomatoes, VoterFamily.Wiki).map(f => FamilyTook(FamilyPick(f, "1", SourceRecord(tempo))))
    val weighed = Seq(SourceRecord(tempo, Map("imdb" -> "tt0307553")), old)
    Agreement.agreed(dance, takers) should not be empty
    Agreement.agreed(dance, takers :+ FamilyVerdict(VoterFamily.Imdb, None, weighed, leaning = Some(old))) shouldBe None
    Agreement.agreed(dance, takers :+ FamilyVerdict(VoterFamily.Imdb, None, Seq(SourceRecord(klondike1932)), leaning = Some(SourceRecord(klondike1932)))) should not be empty
  }

  it should "count as one family dissenting, which a wider agreement outweighs" in {
    // a turn-down is one family's evidence against the film, as a family taking another is — not a veto
    val tempo   = SourceRecord(film("Tempo", 2003, "Eric Styles"), Map("imdb" -> "tt0307553"))
    val old     = SourceRecord(film("Old", 2021, "M. Night Shyamalan"), Map("imdb" -> "tt10954652"))
    val bare    = Seq(listing(KinoMuza, "Tempo"))
    val takers  = Seq(VoterFamily.Wiki, VoterFamily.Filmweb, VoterFamily.RottenTomatoes, VoterFamily.Metacritic)
      .map(f => FamilyTook(FamilyPick(f, "1", tempo)))
    val imdb    = FamilyVerdict(VoterFamily.Imdb, None, Seq(tempo, old), leaning = Some(old))
    Agreement.agreed(bare, takers :+ imdb) should not be empty
    Agreement.agreed(bare, takers.take(3) :+ imdb) shouldBe None
  }

  it should "not turn it down for an edition of the film itself" in {
    // UK "Ken Russell's The Devils presented by Deeper Into Movies" (fixture identity-unmatched): IMDb and Wikidata take
    // the 1971 film, Metacritic leans to it; RT weighed it and leans to its own undated "Director's Cut" page — the same
    // work, no other film
    val devils   = SourceRecord(film("The Devils", 1971, "Ken Russell", 111), Map("imdb" -> "tt0066993"))
    val cut      = SourceRecord(Film("Ken Russell's The Devils: The Director's Cut", directors = Some(Seq("Ken Russell"))),
      Map("rt" -> "ken_russells_the_devils"))
    val billed   = Seq(listing(KinoMuza, "Ken Russell's The Devils presented by Deeper Into Movies", director = Some("Ken Russell")))
    val agreeing = Seq(FamilyTook(FamilyPick(VoterFamily.Imdb, "tt0066993", devils)), FamilyTook(FamilyPick(VoterFamily.Wiki, "Q655996", devils)),
      FamilyVerdict(VoterFamily.Metacritic, None, Seq(devils), leaning = Some(devils)))
    Agreement.agreed(billed, agreeing :+ FamilyVerdict(VoterFamily.RottenTomatoes, None, Seq(devils, cut), leaning = Some(cut))) should not be empty
    // a record crediting no director is no edition known to be the film's, and turns it down
    val undirected = SourceRecord(Film("Ken Russell's The Devils: The Director's Cut"))
    thePoint {
      Agreement.agreed(billed, agreeing :+ FamilyVerdict(VoterFamily.RottenTomatoes, None, Seq(devils, undirected), leaning = Some(undirected))) shouldBe None
    }
  }

  it should "not turn it down when the listing's own year or director contradicts the film it leans to" in {
    // DE "Überleben" (fixture identity-unmatched): the venue credits Danial Miller in 2020; Filmweb leans to the 2022
    // "Survive" by another director
    val survive2020 = SourceRecord(film("Survive", 2020, "Danial Miller", 80), Map("imdb" -> "tt11465950"))
    val survive2022 = SourceRecord(film("Survive", 2022, "Lee Yoon-ji", 92))
    val credited    = Seq(listing(KinoMuza, "Survive", year = Some(2020), director = Some("Danial Miller")))
    val takers      = Seq(VoterFamily.Imdb, VoterFamily.Wiki).map(f => FamilyTook(FamilyPick(f, "1", survive2020)))
    val filmweb     = FamilyVerdict(VoterFamily.Filmweb, None, Seq(survive2020, survive2022), leaning = Some(survive2022))
    Agreement.agreed(credited, takers :+ filmweb) should not be empty
    Agreement.agreed(Seq(listing(KinoMuza, "Survive")), takers :+ filmweb) shouldBe None
  }

  it should "count a feed catalogue's contradicting facts as one vote against the film, a venue's as a veto" in {
    // DE Roxy Kitzingen "To The Bone": Filmstarts' feed copies Erin Li's 2014 short's year and director onto a screening
    // the venue's own page bills as Noxon's 2017 feature — the catalogue's claim, weighed, not the venue's word
    val feature  = SourceRecord(film("To the Bone", 2017, "Marti Noxon", 107), Map("imdb" -> "tt5541240"))
    val fed      = listing(KinoMuza, "To The Bone", year = Some(2014), director = Some("Erin Li"))
      .copy(catalogueIds = Seq(services.identity.vocabulary.CatalogueId("webedia", "227420")))
    fed.factsFromCatalogue shouldBe true
    val three    = Seq(VoterFamily.Imdb, VoterFamily.Wiki, VoterFamily.RottenTomatoes).map(f => FamilyTook(FamilyPick(f, "1", feature)))
    val leaning  = FamilyVerdict(VoterFamily.Metacritic, None, Seq(feature), leaning = Some(feature))
    Agreement.agreed(Seq(fed), three) shouldBe None
    Agreement.agreed(Seq(fed), three :+ leaning).map(_.record) shouldBe Some(feature)
    val stated   = fed.copy(catalogueIds = Nil)
    stated.factsFromCatalogue shouldBe false
    Agreement.agreed(Seq(stated), three :+ leaning) shouldBe None
    // kinoprogramm.com's film page, which its feed serves as every venue's, states its catalogue's facts too
    stated.copy(page = Some("https://www.kinoprogramm.com/kinofilm/to-the-bone-1")).factsFromCatalogue shouldBe true
    // a ticketing platform's event page is the venue's own: each venue types its own facts there
    stated.copy(page = Some("https://www.bilety24.pl/kino/776-crash-pokaz-w-dkf-megaron--164901?id=991024")).factsFromCatalogue shouldBe false
    stated.copy(page = Some("https://www.sfr.pl/wydarzenie/1159/roza")).factsFromCatalogue shouldBe false
    // a listings site's film page is ITS catalogue entry, the one page every venue's listing links (Flicks, for every UK
    // and US venue): the facts read off it are that catalogue's claim. What the venue's day listing states itself (the
    // card's directors and running time) stays the venue's
    val flicks = stated.copy(page = Some("https://www.flicks.us/movie/a-night-at-the-opera/"),
      catalogueIds = Seq(services.identity.vocabulary.CatalogueId("flicks", "21959")))
    thePoint {
      flicks.factsFromCatalogue shouldBe false
      flicks.copy(facts = Listing.Facts.WithPage).factsFromCatalogue shouldBe true
      stated.copy(page = Some("https://www.bilety24.pl/kino/776-crash-pokaz-w-dkf-megaron--164901?id=991024"), facts = Listing.Facts.WithPage)
        .factsFromCatalogue shouldBe false
    }
  }

  it should "not turn it down when its evidence leans to no film at all" in {
    // US "Spider Baby" (fixture identity-unmatched): Metacritic weighed Hill's film among Spider-Man films, 5.3% the best,
    // 3.0% the next — no film its evidence favours, so no evidence against the one three families took
    val spider  = SourceRecord(film("Spider Baby or, The Maddest Story Ever Told", 1967, "Jack Hill", 81).copy(alternativeTitles = Seq("Spider Baby")),
      Map("imdb" -> "tt0058606"))
    val bare    = Seq(listing(KinoMuza, "Spider Baby"))
    val takers  = Seq(VoterFamily.Imdb, VoterFamily.Wiki, VoterFamily.RottenTomatoes).map(f => FamilyTook(FamilyPick(f, "1", spider)))
    Agreement.agreed(bare, takers :+ FamilyVerdict(VoterFamily.Metacritic, None, Seq(spider))) should not be empty
  }

  it should "not turn it down while that film is the one its own evidence leans to" in {
    // PL "Sukienka" (fixture identity-unmatched): RT weighed "The Dress" at 6.0%, its runner-up at 2.7% — below its cut, but
    // the film its evidence favours; Tempo's IMDb weighed it at 2.9% under "Old" at 33%, and leaned to that
    val dress  = film("The Dress", 2020, "Tadeusz Łysiak", 30)
    val bare   = Seq(listing(KinoMuza, "Sukienka"))
    val takers = Seq(VoterFamily.Imdb, VoterFamily.Wiki, VoterFamily.Filmweb).map(f => FamilyTook(FamilyPick(f, "1", SourceRecord(dress.copy(alternativeTitles = Seq("Sukienka"))))))
    val rt     = SourceRecord(dress.copy(year = None))
    Agreement.agreed(bare, takers :+ FamilyVerdict(VoterFamily.RottenTomatoes, None, Seq(rt), leaning = Some(rt))) should not be empty
    Agreement.agreed(bare, takers :+ FamilyVerdict(VoterFamily.RottenTomatoes, None, Seq(rt), leaning = Some(SourceRecord(klondike1932)))) shouldBe None
  }

  "Families leaning to the film others took" should "complete the agreement, never make one alone" in {
    // PL "Kafarnaum" (fixture identity-unmatched): Wikidata and Filmweb take Labaki's 2018 film; IMDb leans to it at 33.0%
    // beside 3.1%, below its cut
    val capernaum = film("Capernaum", 2018, "Nadine Labaki", 126).copy(alternativeTitles = Seq("Kafarnaum"))
    val record    = SourceRecord(capernaum, Map("imdb" -> "tt8267604"))
    val bare      = Seq(listing(KinoMuza, "Kafarnaum"))
    val took      = (family: VoterFamily) => FamilyTook(FamilyPick(family, "1", record))
    val leaned    = (family: VoterFamily) => FamilyVerdict(family, None, Seq(record), leaning = Some(record))
    Agreement.agreed(bare, Seq(took(VoterFamily.Wiki), took(VoterFamily.Filmweb))) shouldBe None
    val agreed = Agreement.agreed(bare, Seq(took(VoterFamily.Wiki), took(VoterFamily.Filmweb), leaned(VoterFamily.Imdb)))
    thePoint {
      agreed.map(a => (a.families, a.leaning)) shouldBe Some((Set(VoterFamily.Wiki, VoterFamily.Filmweb), Set(VoterFamily.Imdb)))
      Agreement.agreed(bare, Seq(took(VoterFamily.Wiki), leaned(VoterFamily.Imdb))) shouldBe None
      Agreement.agreed(bare, Seq(took(VoterFamily.Wiki), leaned(VoterFamily.Filmweb), leaned(VoterFamily.Imdb))) should not be empty
      Agreement.agreed(bare, Seq(leaned(VoterFamily.Wiki), leaned(VoterFamily.Filmweb), leaned(VoterFamily.Imdb))) shouldBe None
    }
  }

  it should "not complete it when the listing's title is only the film's translation, and another film's own — three takers do" in {
    // PL "Obcy w domu" (fixture identity-unmatched, labelled the 1986 Polish film): Wikidata and Filmweb take "Hider in the
    // House" (1989), released in Poland under that title, IMDb leaning to it — but IMDb also weighed the film whose
    // original title the listing bills
    val hider  = SourceRecord(film("Hider in the House", 1989, "Matthew Patrick", 108).copy(alternativeTitles = Seq("Obcy w domu")),
      Map("imdb" -> "tt0097503"))
    val polish = SourceRecord(Film("Obcy w domu", Some("Obcy w domu"), Nil, Some(1986), Some(72), Some(Nil), None, None),
      Map("imdb" -> "tt7605088"))
    val bare   = Seq(listing(KinoMuza, "Obcy w domu"))
    val took   = (family: VoterFamily) => FamilyTook(FamilyPick(family, "1", hider))
    val imdb   = FamilyVerdict(VoterFamily.Imdb, None, Seq(hider, polish), leaning = Some(hider))
    Agreement.agreed(bare, Seq(took(VoterFamily.Wiki), took(VoterFamily.Filmweb), imdb)) shouldBe None
    Agreement.agreed(bare, Seq(took(VoterFamily.Wiki), took(VoterFamily.Filmweb), imdb.copy(weighed = Seq(hider)))) should not be empty
    Agreement.agreed(bare, Seq(took(VoterFamily.Wiki), took(VoterFamily.Filmweb), took(VoterFamily.RottenTomatoes), imdb)) should not be empty
  }

  "A family leaning to the film the model votes for" should "complete the agreement through the model's record, as it links the two" in {
    // PL "11. UFF - Demony" (fixture identity-unmatched): Filmweb takes Vorozhbit's "Demony" (2026); the model leans to
    // TMDB's "Демони" (2027, alternatively "Demony") by her, and IMDb leans to "Demons" (2026), which TMDB's record
    // names by its IMDb id though its English title is not Filmweb's
    val filmweb = SourceRecord(film("Demony", 2026, "Natalya Vorozhbit", 110), Map("filmweb" -> "10131126"))
    val tmdb    = SourceRecord(Film("Демони", Some("Демони"), Seq("Demony", "Demons"), Some(2027), Some(110),
      Some(Seq("Наталія Ворожбит")), None, None), Map("tmdb" -> "1085176", "imdb" -> "tt20149536"))
    val imdb    = SourceRecord(film("Demons", 2026, "Natalya Vorozhbit", 110), Map("imdb" -> "tt20149536"))
    val bare    = Seq(listing(KinoMuza, "Demony"))
    val verdicts = Seq(FamilyTook(FamilyPick(VoterFamily.Filmweb, "10131126", filmweb)),
      FamilyVerdict(VoterFamily.Imdb, None, Seq(imdb), leaning = Some(imdb)))
    val agreed = Agreement.agreed(bare, verdicts, modelVote = Some(tmdb))
    agreed.map(a => (a.families, a.leaning, a.corroborated)) shouldBe Some((Set(VoterFamily.Filmweb), Set(VoterFamily.Imdb), Set(Agreement.ModelVote)))
    // the film the model voted for is TMDB's: the agreement names it by its ids
    agreed.map(a => (a.crossId("tmdb"), a.crossId("imdb"), a.crossId("filmweb"))) shouldBe Some((Some("1085176"), Some("tt20149536"), Some("10131126")))
    Agreement.agreed(bare, verdicts) shouldBe None   // no record links IMDb's to Filmweb's
  }

  it should "not name the agreed film when a taker's own record holds the model's film apart, though an undated one shares its title" in {
    // DE "Archiv Negativ: Turksib" (recording 38713274617): IMDb and Filmweb take Turin's 1929 "Turksib", RT its undated
    // page of it; the model leans to TMDB's 1986 "На перевале" (alternatively "Turksib"), which RT's undated record alone
    // matches by title. Its ids named the agreed film: the 1986 film was served for the 1929 documentary
    val turin   = film("Turksib", 1929, "Victor A. Turin", 57)
    val imdb    = SourceRecord(turin, Map("imdb" -> "tt0020523"))
    val filmweb = SourceRecord(turin.copy(runtime = Some(75)), Map("filmweb" -> "398154"))
    val rt      = SourceRecord(turin.copy(year = None), Map("rt" -> "turksib"))
    val pass    = SourceRecord(Film("На перевале", Some("На перевале"), Seq("Турксиб", "Na perevale", "Turksib"), Some(1986), Some(73),
      Some(Seq("Тұңғышбай Жаманқұлов")), None, None), Map("tmdb" -> "1400057", "imdb" -> "tt0275745"))
    val bare    = Seq(listing(KinoMuza, "Archiv Negativ: Turksib"))
    val verdicts = Seq(FamilyTook(FamilyPick(VoterFamily.Imdb, "tt0020523", imdb)), FamilyTook(FamilyPick(VoterFamily.RottenTomatoes, "turksib", rt)),
      FamilyTook(FamilyPick(VoterFamily.Filmweb, "398154", filmweb)))
    val agreed = Agreement.agreed(bare, verdicts, modelVote = Some(pass))
    agreed.map(a => (a.crossId("tmdb"), a.crossId("imdb"), a.corroborated)) shouldBe Some((None, Some("tt0020523"), Set.empty))
  }

  "A venue's catalogue naming the film a family took by its id" should "complete two takers' agreement" in {
    // PL "Imago" (fixture identity-unmatched): the venue lists Filmweb's 872645, which Filmweb takes — Chajdas's 2023
    // film, which Metacritic takes undated
    val imago    = film("Imago", 2023, "Olga Chajdas", 113)
    val verdicts = Seq(FamilyTook(FamilyPick(VoterFamily.Filmweb, "872645", SourceRecord(imago, Map("filmweb" -> "872645")))),
      FamilyTook(FamilyPick(VoterFamily.Metacritic, "imago", SourceRecord(imago.copy(year = None), Map("metacritic" -> "imago")))))
    def catalogued(id: String) = Seq(listing(KinoMuza, "Imago", year = Some(2023)).copy(catalogueIds = Seq(services.identity.vocabulary.CatalogueId("filmweb", id))))
    Agreement.agreed(catalogued("872645"), verdicts).map(_.corroborated) shouldBe Some(Set(Agreement.Catalogue))
    Agreement.agreed(catalogued("999"), verdicts) shouldBe None
    // IMDb weighed Zengotita's 2025 short, "Imago" in the original, beside Chajdas's own record, "Imago" in the original
    // too: the title the venue bills is the agreed film's own, not only a translation another film's original shares
    val short   = SourceRecord(film("Imago", 2025, "Ariel Zengotita", 13).copy(originalTitle = Some("Imago")), Map("imdb" -> "tt38781946"))
    val chajdas = SourceRecord(imago.copy(originalTitle = Some("Imago")), Map("imdb" -> "tt14417122"))
    val weighed = (records: Seq[SourceRecord]) => verdicts :+ FamilyVerdict(VoterFamily.Imdb, None, records)
    thePoint {
      Agreement.agreed(catalogued("872645"), weighed(Seq(short))) shouldBe None
      Agreement.agreed(catalogued("872645"), weighed(Seq(short, chajdas))) should not be empty
    }
  }

  "The listing's own year and director, or the model leaning to the film," should "complete two takers' agreement" in {
    // DE "Die Story von Joanna" (fixture identity-unmatched): Wikidata and Filmweb take Damiano's 1975 film, which the venue
    // credits to him in 1975; US "AKW"-style: two takers and the TMDB film the model leans to, linked by its IMDb id
    val joanna = SourceRecord(film("Die Story von Joanna", 1975, "Gerard Damiano", 105), Map("imdb" -> "tt0073750"))
    val took   = (family: VoterFamily) => FamilyTook(FamilyPick(family, "1", joanna))
    val two    = Seq(took(VoterFamily.Wiki), took(VoterFamily.Filmweb))
    Agreement.agreed(Seq(listing(KinoMuza, "Die Story von Joanna")), two) shouldBe None
    Agreement.agreed(Seq(listing(KinoMuza, "Die Story von Joanna", year = Some(1975), director = Some("Gerard Damiano"))), two)
      .map(_.corroborated) shouldBe Some(Set(Agreement.ListingFacts))
    Agreement.agreed(Seq(listing(KinoMuza, "Die Story von Joanna", year = Some(1975), director = Some("Jess Franco"))), two) shouldBe None
    val lean = SourceRecord(Film("", None, Nil, None, None, None, None, None), Map("tmdb" -> "40023", "imdb" -> "tt0073750"))
    thePoint {
      Agreement.agreed(Seq(listing(KinoMuza, "Die Story von Joanna")), two, modelVote = Some(lean)).map(_.corroborated) shouldBe
        Some(Set(Agreement.ModelVote))
      Agreement.agreed(Seq(listing(KinoMuza, "Die Story von Joanna")), two, modelVote = Some(lean.copy(crossIds = Map("imdb" -> "tt0000001")))) shouldBe None
    }
  }

  "The listing's own year, director and running time" should "complete one taker's agreement, as two votes of the venue's own" in {
    // DE "Pettersson und Findus Mitmachkino 2" (fixture identity-unmatched): IMDb alone takes it, its record dating it
    // nowhere; the venues credit its three directors and its 59 minutes
    val mitmachkino = SourceRecord(Film("Pettersson und Findus Mitmachkino 2", None, Nil, None, Some(59), Some(Seq("Dirk Hampel")),
      None, None), Map("imdb" -> "tt41600591"))
    val imdb = Seq(FamilyTook(FamilyPick(VoterFamily.Imdb, "tt41600591", mitmachkino)))
    def billed(year: Option[Int] = Some(2024), director: Option[String] = Some("Dirk Hampel"), runtime: Option[Int] = Some(59)) =
      Seq(listing(KinoMuza, "Pettersson und Findus Mitmachkino 2", year, director, runtime))
    Agreement.agreed(billed(), imdb).map(_.corroborated) shouldBe Some(Set(Agreement.ListingFacts, Agreement.ListingRuntime))
    Agreement.agreed(billed(runtime = Some(75)), imdb) shouldBe None
    Agreement.agreed(billed(runtime = None), imdb) shouldBe None
    Agreement.agreed(billed(director = Some("Jess Franco")), imdb) shouldBe None
    Agreement.agreed(billed(director = None), imdb) shouldBe None
    // a record dating the film ten years before the venue does is not it; one within a year is
    val dated = (year: Int) => Seq(FamilyTook(FamilyPick(VoterFamily.Imdb, "tt41600591",
      mitmachkino.copy(film = mitmachkino.film.copy(year = Some(year))))))
    Agreement.agreed(billed(), dated(2014)) shouldBe None
    Agreement.agreed(billed(), dated(2023)).map(_.corroborated) shouldBe Some(Set(Agreement.ListingFacts, Agreement.ListingRuntime))
    // the running time alone is no vote: it counts only beside the venue's crediting the director
    val widely = Seq(models.KinoMuza, models.KinoApollo, models.Rialto).map(listing(_, "Pettersson und Findus Mitmachkino 2", runtime = Some(59)))
    thePoint {
      Agreement.agreed(widely, dated(2026), thisYear = Some(2026)) shouldBe None
    }
  }

  "A venue's own running time" should "rule out an older film it runs well short of, never a current one nor a silent one" in {
    // DE Neue Post's "WHEN PIGS FLY" at 80 minutes: Riedmayr's 2026 documentary, not Sara Driver's 94-minute 1993 film,
    // which IMDb, Wikidata and Filmweb take
    def took(record: Film) = Seq(VoterFamily.Imdb, VoterFamily.Wiki, VoterFamily.Filmweb)
      .map(family => FamilyTook(FamilyPick(family, "1", SourceRecord(record, Map("imdb" -> "tt0108554")))))
    def billed(title: String, runtime: Int) = Seq(listing(KinoMuza, title, runtime = Some(runtime)))
    val pigs = film("When Pigs Fly", 1993, "Sara Driver", 94)
    Agreement.agreed(billed("WHEN PIGS FLY", 80), took(pigs), thisYear = Some(2026)) shouldBe None
    // within the slack, or longer (adverts, a relay's intervals), it says nothing
    Agreement.agreed(billed("WHEN PIGS FLY", 86), took(pigs), thisYear = Some(2026)).map(_.record.film.title) shouldBe Some("When Pigs Fly")
    Agreement.agreed(billed("WHEN PIGS FLY", 130), took(pigs), thisYear = Some(2026)).map(_.record.film.title) shouldBe Some("When Pigs Fly")
    // a record of this year may hold its running time before the cut is final (UK "Street Fighter")
    Agreement.agreed(billed("Street Fighter", 100), took(film("Street Fighter", 2026, "Kitao Sakurai", 127)), thisYear = Some(2026))
      .map(_.record.film.title) shouldBe Some("Street Fighter")
    // a silent film runs at the speed it is projected (PL "Dni Kina Niemego - 100 lat temu: SYMFONIA ZMYSŁÓW")
    Agreement.agreed(billed("Flesh and the Devil", 90), took(film("Flesh and the Devil", 1926, "Clarence Brown", 112)), thisYear = Some(2026))
      .map(_.record.film.title) shouldBe Some("Flesh and the Devil")
    // the refusal says why
    Agreement.weighed(billed("WHEN PIGS FLY", 80), took(pigs), thisYear = Some(2026)).refused shouldBe
      Some("no agreement on 'When Pigs Fly' (1993): the venue runs it 80′, more than 10′ short of its 94′")
  }

  it should "say nothing of the film when the slot screens a part of it, nor when it is no running time a feature has" in {
    def took(record: Film) = Seq(VoterFamily.Imdb, VoterFamily.Wiki, VoterFamily.Filmweb)
      .map(family => FamilyTook(FamilyPick(family, "1", SourceRecord(record, Map("imdb" -> "tt0090015")))))
    def billed(title: String, runtime: Int) = Seq(listing(KinoMuza, title, runtime = Some(runtime)))
    val shoah = film("Shoah", 1985, "Claude Lanzmann", 566)
    // a part the title bills: the first of Shoah's two evenings
    Agreement.agreed(billed("Shoah – Teil 1", 300), took(shoah), thisYear = Some(2026)).map(_.record.film.title) shouldBe Some("Shoah")
    // a half before an intermission, the title billing no part
    Agreement.agreed(billed("Shoah", 273), took(shoah), thisYear = Some(2026)).map(_.record.film.title) shouldBe Some("Shoah")
    // a running time no screened film has, or a short's
    Agreement.agreed(billed("Shoah", 6000), took(shoah), thisYear = Some(2026)).map(_.record.film.title) shouldBe Some("Shoah")
    val pigs = film("When Pigs Fly", 1993, "Sara Driver", 94)
    Agreement.agreed(billed("WHEN PIGS FLY", 50), took(pigs), thisYear = Some(2026)).map(_.record.film.title) shouldBe Some("When Pigs Fly")
    // a part the film's own title numbers is the film's, and its running time still counts
    val dune = film("Dune: Part Two", 2024, "Denis Villeneuve", 166)
    thePoint {
      Agreement.agreed(billed("Dune: Part Two", 120), took(dune), thisYear = Some(2026)) shouldBe None
    }
  }

  "A year the title bills" should "rule out a film it dates away, but not a festival's year beside the work" in {
    // DE "Weihnachten mit den Drei Herren 2026", a band's Christmas show its feed filed as Epstein's 1927 "The Three-Sided
    // Mirror": the families searched the copied original title and took the 1927 film
    def took(record: Film) = Seq(VoterFamily.Imdb, VoterFamily.Wiki, VoterFamily.Filmweb)
      .map(family => FamilyTook(FamilyPick(family, "1", SourceRecord(record, Map("imdb" -> "tt0017938")))))
    val mirror = film("Weihnachten mit den Drei Herren", 1927, "Jean Epstein", 40)
    Agreement.agreed(Seq(listing(KinoMuza, "Weihnachten mit den Drei Herren 2026")), took(mirror)) shouldBe None
    Agreement.weighed(Seq(listing(KinoMuza, "Weihnachten mit den Drei Herren 2026")), took(mirror)).refused shouldBe
      Some("no agreement on 'Weihnachten mit den Drei Herren' (1927): 'Weihnachten mit den Drei Herren 2026' bills 2026")
    Agreement.agreed(Seq(listing(KinoMuza, "Weihnachten mit den Drei Herren")), took(mirror)).map(_.record.film.year) shouldBe Some(Some(1927))
    val nadprirozenych = film("O vecech nadprirozených", 1958, "Jirí Krejcík", 90)
    thePoint {
      Agreement.agreed(Seq(listing(KinoMuza, "O vecech nadprirozených - Von übernatürlichen Dingen | Tschechischer Filmmittwoch | TDKT 2026")),
        took(nadprirozenych)).map(_.record.film.year) shouldBe Some(Some(1958))
    }
  }

  "A feed's copied original title one edit from the billing" should "name no film the families take by it" in {
    // DE Filmforum Landsberg's "Ganes", the Ladin band: kinoheld's page copied "Ganges" and Osorio's credit from the 2019
    // documentary its search hit, and the families searched that copy
    val ganges = film("Ganges", 2019, "Talía Carolina Osorio", 75)
    val took = Seq(VoterFamily.Imdb, VoterFamily.Wiki, VoterFamily.Filmweb)
      .map(family => FamilyTook(FamilyPick(family, "1", SourceRecord(ganges, Map("imdb" -> "tt10475856")))))
    val billed = listing(KinoMuza, "Ganes").copy(originalTitle = Some("Ganges"))
    Agreement.agreed(Seq(billed.copy(page = Some("https://www.kinoheld.de/film/ganes"))), took) shouldBe None
    // the venue's own original title is its claim: the families' film stands
    Agreement.agreed(Seq(billed), took).flatMap(_.record.film.year) shouldBe Some(2019)
  }

  "A TMDB-keyed feed's copied original title" should "name only the film it links, never another the families take by it" in {
    // DE Babylon Hagen's "Heimsuchung": Cineamo links Abdel-Salam's 2023 film (1089789m) and copies its English title
    // "Smother", which Filmweb, Metacritic, RT and Wikidata searched and agreed as Di Meglio's 2008 "Smother"
    val smother = film("Das Muttersöhnchen", 2007, "Vince Di Meglio", 92).copy(originalTitle = Some("Smother"))
    def took(tmdb: String) = Seq(VoterFamily.Filmweb, VoterFamily.Metacritic, VoterFamily.RottenTomatoes, VoterFamily.Wiki)
      .map(family => FamilyTook(FamilyPick(family, "1", SourceRecord(smother, Map("imdb" -> "tt0867591", "tmdb" -> tmdb)))))
    val billed = listing(KinoMuza, "Heimsuchung").copy(originalTitle = Some("Smother"))
    def linking(id: String) = billed.copy(catalogueIds = Seq(CatalogueId(CatalogueSources.Cineamo, id)))
    Agreement.agreed(Seq(linking("1089789m")), took("16699")) shouldBe None
    // the copy names the film the feed links: the families taking that film stand
    Agreement.agreed(Seq(linking("16699m")), took("16699")).flatMap(_.record.film.year) shouldBe Some(2007)
    // the venue's own original title is its claim
    Agreement.agreed(Seq(billed), took("16699")).flatMap(_.record.film.year) shouldBe Some(2007)
  }

  "A listing billing a cut of the film" should "run as the record, at the cut's running time" in {
    // TMDB and IMDb date "Apocalypse Now" at its 147 theatrical minutes; venues bill the Final Cut (183) and Redux (202)
    val apocalypse = SourceRecord(Film("Apocalypse Now", None, Nil, Some(1979), Some(147), Some(Seq("Francis Ford Coppola")),
      None, None, imdbNumber = 78788), Map("imdb" -> "tt0078788"))
    val imdb = Seq(FamilyTook(FamilyPick(VoterFamily.Imdb, "tt0078788", apocalypse)))
    def billed(runtime: Int) = Seq(listing(KinoMuza, "Apocalypse Now", Some(1979), Some("Francis Ford Coppola"), Some(runtime)))
    Agreement.agreed(billed(183), imdb).map(_.corroborated) shouldBe Some(Set(Agreement.ListingFacts, Agreement.ListingRuntime))
    Agreement.agreed(billed(202), imdb).map(_.corroborated) shouldBe Some(Set(Agreement.ListingFacts, Agreement.ListingRuntime))
    Agreement.agreed(billed(170), imdb) shouldBe None
  }

  "The listing's own year and running time" should "credit one taker's record that names no director, as the venue's two votes" in {
    // PL "Reporterzy wolności - film i spotkanie z twórcami" (fixture identity-unmatched): Filmweb alone takes its 2025
    // record of 49 minutes, crediting nobody; the venue's page states 2025 and 49 minutes
    val reporterzy = SourceRecord(Film("Reporterzy wolności", None, Nil, Some(2025), Some(49), None, None, None),
      Map("filmweb" -> "10131183"))
    val filmweb = Seq(FamilyTook(FamilyPick(VoterFamily.Filmweb, "10131183", reporterzy)))
    def billed(year: Option[Int] = Some(2025), director: Option[String] = Some("Krzysztof Ridan"), runtime: Option[Int] = Some(49)) =
      Seq(listing(KinoMuza, "Reporterzy wolności - film i spotkanie z twórcami", year, director, runtime))
    Agreement.agreed(billed(), filmweb).map(_.corroborated) shouldBe Some(Set(Agreement.ListingFacts, Agreement.ListingRuntime))
    Agreement.agreed(billed(director = None), filmweb).map(_.corroborated) shouldBe Some(Set(Agreement.ListingFacts, Agreement.ListingRuntime))
    // both must agree, the year exactly: a year apart is the slack a crediting director earns
    Agreement.agreed(billed(year = Some(2024)), filmweb) shouldBe None
    Agreement.agreed(billed(runtime = Some(60)), filmweb) shouldBe None
    Agreement.agreed(billed(runtime = None), filmweb) shouldBe None
    Agreement.agreed(billed(year = None), filmweb) shouldBe None
    // a record that names its director is credited by the director, never by the year and running time instead
    val directed = Seq(FamilyTook(FamilyPick(VoterFamily.Filmweb, "10131183",
      reporterzy.copy(film = reporterzy.film.copy(directors = Some(Seq("Jess Franco")))))))
    thePoint {
      Agreement.agreed(billed(director = None), directed) shouldBe None
    }
  }

  "Venues billing the title widely" should "complete two takers' agreement on a current film, unless a listing's facts rule it out" in {
    // UK/US "Festive Fun with Peppa Cinema Experience" (fixture identity-unmatched): IMDb and RT take the 2026 event film,
    // billed by over a hundred venues each; a one-venue "Zamki na piasku" has only its two takers
    val peppa  = SourceRecord(Film("Festive Fun with Peppa Cinema Experience", None, Nil, Some(2026), Some(60), Some(Nil), None, None),
      Map("imdb" -> "tt46666063"))
    val takers = Seq(VoterFamily.Imdb, VoterFamily.RottenTomatoes).map(f => FamilyTook(FamilyPick(f, "1", peppa)))
    val venues = Seq(models.KinoMuza, models.KinoApollo, models.Rialto).map(listing(_, "Festive Fun with Peppa Cinema Experience"))
    Agreement.agreed(venues, takers, thisYear = Some(2026)).map(_.corroborated) shouldBe Some(Set(Agreement.Venues))
    Agreement.agreed(venues.take(2), takers, thisYear = Some(2026)) shouldBe None
    Agreement.agreed(venues, takers, thisYear = Some(2030)) shouldBe None   // an older film's namesake, billed widely now
    Agreement.agreed(venues :+ listing(models.KinoBulgarska, "Festive Fun with Peppa Cinema Experience", year = Some(2019)), takers,
      thisYear = Some(2026)) shouldBe None
  }

  "A relay linking a listings site's entry" should "be read without the entry only when it bills a stage work and links one" in {
    val relay  = listing(KinoMuza, "ReTransmisje Met: Na żywo w HD - Così fan tutte")
    val linked = relay.copy(page = Some("https://www.flicks.co.uk/movie/met-opera-cosi-fan-tutte/"))
    AgreementCandidates.catalogueLinkedRelay(Seq(relay, linked)) shouldBe true
    AgreementCandidates.catalogueLinkedRelay(Seq(relay)) shouldBe false
    AgreementCandidates.catalogueLinkedRelay(Seq(listing(KinoMuza, "Klondike").copy(page = linked.page))) shouldBe false
  }

  "A listing naming a stage work" should "agree on none of its screen namesakes" in {
    val relay = listing(KinoMuza, "ReTransmisje Met: Na żywo w HD - Così fan tutte")
    ListingShape.stagesAWork(relay) shouldBe true
    ListingShape.stagesAWork(listing(KinoMuza, "Klondike")) shouldBe false
    // the work run into a house's word (PL Kino Powiśle) or after its composer (DE) is staged as well
    ListingShape.stagesAWork(listing(KinoMuza, "OPERA-COSI FAN TUTTE")) shouldBe true
    ListingShape.stagesAWork(listing(KinoMuza, "Met Opera 2026/27: Wolfgang Amadeus Mozart COSÌ FAN TUTTE")) shouldBe true
    val brass = film("Così fan tutte", 1992, "Tinto Brass")
    thePoint {
      Agreement.agreed(Seq(relay), Seq(VoterFamily.Imdb, VoterFamily.Wiki, VoterFamily.Filmweb).map(f => FamilyTook(FamilyPick(f, "1", SourceRecord(brass))))) shouldBe None
    }
  }

  it should "agree on a screen adaptation when no listing bills a house and TMDB's own evidence weighs the film best" in {
    // US "MOTHER!" (fixture identity-unmatched): Wikidata takes Aronofsky's film, Metacritic leans to it, and the model's
    // best candidate is it; "Mother" is also an opera's name, but nothing in the billing names a house or a season
    val mother = SourceRecord(film("mother!", 2017, "Darren Aronofsky", 121), Map("imdb" -> "tt5109784", "tmdb" -> "381283"))
    val voters = Seq(FamilyTook(FamilyPick(VoterFamily.Wiki, "Q1", mother)),
      FamilyVerdict(VoterFamily.Metacritic, None, Seq(mother), leaning = Some(mother)))
    val bare   = listing(KinoMuza, "MOTHER!")
    ListingShape.stagesAWork(bare) shouldBe true
    Agreement.agreed(Seq(bare), voters, modelVote = Some(mother)).map(_.record.film.title) shouldBe Some("mother!")
    // without the model's vote the families alone take no stage work's namesake; a house billed keeps it a relay
    Agreement.agreed(Seq(bare), voters) shouldBe None
    val brass  = SourceRecord(film("Così fan tutte", 1992, "Tinto Brass"), Map("tmdb" -> "45"))
    val takers = Seq(VoterFamily.Imdb, VoterFamily.Wiki, VoterFamily.Filmweb).map(f => FamilyTook(FamilyPick(f, "1", brass)))
    Agreement.agreed(Seq(listing(KinoMuza, "OPERA-COSI FAN TUTTE")), takers, modelVote = Some(brass)) shouldBe None
    Agreement.agreed(Seq(listing(KinoMuza, "ReTransmisje Met: Na żywo w HD - Così fan tutte")), takers, modelVote = Some(brass)) shouldBe None
    Agreement.agreed(Seq(listing(KinoMuza, "Così fan tutte")), takers, modelVote = Some(brass)) should not be empty
    // a house's season record is the relay itself, never a screen adaptation
    val season = SourceRecord(film("The Metropolitan Opera 2026/27: Così fan tutte", 2026, "Phelim McDermott"), Map("tmdb" -> "1703620"))
    thePoint {
      Agreement.agreed(Seq(listing(KinoMuza, "Così fan tutte")), Seq(VoterFamily.Imdb, VoterFamily.Wiki, VoterFamily.Filmweb)
        .map(f => FamilyTook(FamilyPick(f, "1", season))), modelVote = Some(season)) shouldBe None
    }
  }

  /** IMDb's answers: every title search `hits`, no director's films, no record -- each record asked told to `onRecord`. */
  private def titling(hits: Seq[SourceHit], onRecord: String => Unit = _ => ()): FamilyAnswers = new FamilyAnswers {
    val family: VoterFamily = VoterFamily.Imdb
    def titled(text: String)     = Answer.Known(hits)
    def directedBy(name: String) = Answer.Known(Nil)
    def record(id: String)       = { onRecord(id); Answer.Known(None) }
  }

  /** `ask` of a family's lookups over `answers` (no venue page), each answer it reads read of them once, in rounds. */
  private def asking(answers: FamilyAnswers, titles: Seq[String])(ask: FamilyLookups => Unit): Unit =
    FamilyResolveKeys.resolved(FamilyResolveKeys.Source(answers, NoFilmLookups))(held => ask(new FamilyLookups(held, titles)))

  // FamilyLookups.roundOf: a round the resolve announces (HeldRoundLookups.prefetch) is held whole, read in ONE round of
  // the family -- its listings' pages, its searches, the records worth reading -- never one round a question.
  "A family's announced round" should "be read in one round: its pages, its searches, then its records" in {
    val hits   = Seq(SourceHit("a", "Klondike", None, None), SourceHit("b", "Klondike Gold", None, None))
    val family = titling(hits)
    val source  = FamilyResolveKeys.Source(family, NoFilmLookups)
    val billed  = listing(KinoMuza, "Klondike")
    val queries = Seq(services.identity.vocabulary.CandidateQuery.Title("Klondike"), services.identity.vocabulary.CandidateQuery.Title("Klondike Gold"))
    val rounds  = scala.collection.mutable.ArrayBuffer.empty[Int]
    HeldAnswers.rounds[FamilyResolveKeys.ResolveKey[?], Unit](keys => { rounds += keys.size; keys.map(_.readFrom(source)) }) { held =>
      val lookups = new FamilyLookups(new FamilyResolveKeys.Held(family.family, held), Seq("Klondike"))
      lookups.prefetch(queries, Nil, Seq(billed))
      lookups.detail(billed): Unit
      val numbered = queries.flatMap(query => lookups.candidates(query).answered.get).map(_.tmdbId).distinct
      lookups.prefetch(Nil, numbered, Nil)
      numbered.foreach(lookups.film(_): Unit)
    }
    thePoint { rounds.toSeq shouldBe Seq(3, 2) }
  }

  "A family's questions" should "fetch a hit's record only if its search ranked it first or its title shares a word, and at most six" in {
    val asked = scala.collection.mutable.ArrayBuffer.empty[String]
    val hits  = Seq(SourceHit("a", "Something Else", None, None), SourceHit("b", "Klondike Gold", None, None),
      SourceHit("c", "Unrelated", None, None), SourceHit("d", "", None, None)) ++
      (1 to 6).map(i => SourceHit(s"k$i", s"Klondike $i", None, None))
    val family = titling(hits, id => { asked += id; () })
    asking(family, Seq("Klondike")) { lookups =>
      val numbered = lookups.candidates(services.identity.vocabulary.CandidateQuery.Title("Klondike")).answered.get
      numbered.foreach(hit => lookups.film(hit.tmdbId))
    }
    asked.toSeq shouldBe Seq("a", "b", "d", "k1", "k2")   // first (any title), a shared word, no title to judge; then the cap of 6
  }

  it should "search no director on a family whose director searches never decided a take, nor a non-Latin title on an English-only one" in {
    val searched = scala.collection.mutable.ArrayBuffer.empty[String]
    def counting(of: VoterFamily) = new FamilyAnswers {
      val family: VoterFamily = of
      def titled(text: String)     = { searched += s"${of.label} title $text"; Answer.Known(Nil) }
      def directedBy(name: String) = { searched += s"${of.label} director $name"; Answer.Known(Nil) }
      def record(id: String)       = Answer.Known(None)
    }
    Seq(VoterFamily.RottenTomatoes, VoterFamily.Metacritic, VoterFamily.Filmweb, VoterFamily.Imdb).foreach { family =>
      asking(counting(family), Nil) { lookups =>
        lookups.candidates(services.identity.vocabulary.CandidateQuery.Director("Andrzej Wajda"))
        lookups.candidates(services.identity.vocabulary.CandidateQuery.Title("Сталкер"))
      }
    }
    searched.toSeq shouldBe Seq("filmweb title Сталкер", "imdb director Andrzej Wajda", "imdb title Сталкер")
  }

  "A family taking no film" should "be asked each question once: its lean is read off the resolve that took none, not a second one" in {
    // replayed on the unmatched clusters (2026-10-05): the second resolve was 34–45% of each family's cost
    val bare  = Seq(listing(KinoMuza, "Klondike"))
    val held  = new HeldFamilyAnswers(VoterFamily.RottenTomatoes, Map("a" -> SourceRecord(klondike2022), "b" -> SourceRecord(klondike1932)))
    val asked = scala.collection.mutable.ArrayBuffer.empty[String]
    val counted = new CountedFamilyAnswers(held, {
      case search @ (_: FamilyKeys.Titled | _: FamilyKeys.Directed) => asked += search.question
      case _                                                       => ()
    })
    val verdict = new FamilyIdentification(normalizer, IdentityCalibration.resolver).verdict(bare, FamilyResolveKeys.Source(counted, NoFilmLookups))
    verdict.answered.map(_.pick) shouldBe Some(None)
    asked.groupBy(identity).collect { case (question, times) if times.size > 1 => question } shouldBe empty
  }

  "A family's resolve of a listing a TMDB-keyed feed links" should "read the link as nothing: the family numbers its own films, never TMDB's" in {
    // DE Moviemento's "Der Film 444 und ein Treffen mit dem Protagonisten und dem Autor": Cineamo links 1669788m (TMDB's
    // "444", 2026) and copies its title "444" as the original. Read against a family's numbers, the link named another
    // film than every one the family held, so each was denied as "named only by the title its feed copied" — and the
    // families that had agreed on IMDb's tt33394780 agreed on nothing.
    val film444 = film("444", 2026, "Aleksandr Petrov", 90)
    val bare = listing(KinoMuza, "Der Film 444 und ein Treffen mit dem Protagonisten und dem Autor").copy(originalTitle = Some("444"))
    val fed  = bare.copy(catalogueIds = Seq(services.identity.vocabulary.CatalogueId("cineamo", "1669788m")))
    def chosen(of: Listing) = new FamilyIdentification(normalizer, IdentityCalibration.resolver).verdict(Seq(of), FamilyResolveKeys.Source(new HeldFamilyAnswers(VoterFamily.Imdb,
      Map("tt33394780" -> SourceRecord(film444, Map("imdb" -> "tt33394780")))),
      NoFilmLookups)).answered.map(verdict => verdict.pick.map(_.record.film).orElse(verdict.leaning.map(_.film)))
    chosen(bare) shouldBe Some(Some(film444))
    chosen(fed) shouldBe chosen(bare)
  }

  "A family whose questions are not answered yet" should "pick nothing yet — a gap, not a verdict" in {
    val bare = Seq(listing(KinoMuza, "Klondike"))
    new FamilyIdentification(normalizer, IdentityCalibration.resolver).verdict(bare, FamilyResolveKeys.Source(new HeldFamilyAnswers(VoterFamily.Imdb, Map.empty, unanswered = true), NoFilmLookups)) shouldBe Answer.Unknown
  }

  "Two records of one film in two languages" should "be the same film by director, year and a shared title word" in {
    SameFilm.equivalent(film("Die Unbeugsamen", 2021, "Torsten Körner"), film("Die Unbeugsamen – The Undefeated", 2021, "Torsten Körner")) shouldBe true
    SameFilm.equivalent(klondike2022, klondike1932) shouldBe false
  }

  "Two records of one film crediting its director in two transliterations" should "be the same film by title, year and running time" in {
    // DE "Maria's Lovers" (fixture identity-unmatched): Filmweb's "Andriej Konczałowski", IMDb's "Andrei Konchalovsky"
    val filmweb = film("Kochankowie Marii", 1984, "Andriej Konczałowski", 109).copy(originalTitle = Some("Maria's Lovers"))
    val imdb    = film("Maria's Lovers", 1984, "Andrei Konchalovsky", 109)
    SameFilm.equivalent(filmweb, imdb) shouldBe true
    SameFilm.equivalent(filmweb, imdb.copy(runtime = Some(95))) shouldBe false
    SameFilm.equivalent(filmweb, imdb.copy(year = Some(1985))) shouldBe false
    SameFilm.equivalent(film("Klondike", 2022, "Phil Rosen", 100), klondike2022) shouldBe false
  }

  "a listing's title" should "name a film whose title only adds a leading article, and no film by a bare article-led fragment" in {
    // DE Zeughauskino "Camp der Verlorenen": TMDB titles Sembène's Camp de Thiaroye "Das Camp der Verlorenen"
    val camp = film("Das Camp der Verlorenen", 1988, "Ousmane Sembène", 154)
    Agreement.namesIt(listing(KinoMuza, "Camp der Verlorenen"), Seq(camp)) shouldBe true
    Agreement.namesIt(listing(KinoMuza, "Night at the Opera"), Seq(film("A Night at the Opera", 1935, "Sam Wood"))) shouldBe true
    // one word after the article is too few to be the film's own title ("Devil" is not "The Devil")
    Agreement.namesIt(listing(KinoMuza, "Devil"), Seq(film("The Devil", 1908, "D. W. Griffith"))) shouldBe false
    Agreement.namesIt(listing(KinoMuza, "Camp"), Seq(camp)) shouldBe false
  }

  it should "name no film by the decoration its normalised title drops" in {
    // PL Kino MOK Międzyrzecz "Lalka PREMIERA" (cleaned "Lalka"): the premiere names no "Premiera" (1976)
    val premiere = listing(KinoMuza, "Lalka PREMIERA").copy(title = "Lalka premiera", cleanTitle = "Lalka")
    Agreement.namesIt(premiere, Seq(film("Premiera", 1976, "Jerzy Hoffman"))) shouldBe false
    Agreement.namesIt(premiere, Seq(film("Lalka", 2026, "Maciej Kawalski"))) shouldBe true
    // a programme prefix the cleaned title keeps still names its film
    Agreement.namesIt(listing(KinoMuza, "WAJDA: re-wizje: Bez znieczulenia"), Seq(film("Bez znieczulenia", 1978, "Andrzej Wajda"))) shouldBe true
  }

  it should "name no film by the event its search form drops" in {
    // UK The Garden Cinema "Le Moulin + Q&A" (PR #230's capture), searched as "Le Moulin": IMDb and RT took "Q & A" (1990)
    val moulin = listing(KinoMuza, "Le Moulin + Q&A").copy(searchTitle = Some("Le Moulin"))
    Agreement.namesIt(moulin, Seq(film("Q & A", 1990, "Sidney Lumet"))) shouldBe false
    Agreement.namesIt(moulin, Seq(film("Le Moulin", 2017, "Huang Ya-li"))) shouldBe true
    // a search form dropping a second title, not an event a "+" bolts on, still lets that title name its film
    val bilingual = listing(KinoMuza, "BARWY OCHRONNE / CAMOUFLAGE").copy(searchTitle = Some("BARWY OCHRONNE"))
    thePoint {
      Agreement.namesIt(bilingual, Seq(Film("Камуфляж", Some("Камуфляж"), Seq("Camouflage"), Some(2026), None, None, None, None))) shouldBe true
      // a search form keeping the film names it still
      Agreement.namesIt(listing(KinoMuza, "Kino Konesera: Róża").copy(searchTitle = Some("Róża")), Seq(film("Róża", 2011, "Wojciech Smarzowski"))) shouldBe true
    }
  }

  it should "name a film's title only as part of another candidate's title it bills whole" in {
    // PL "Kacper i Emma – najlepsi przyjaciele Edukacja Młode Horyzonty": the 2026 "Najlepsi przyjaciele" is named only
    // within the 2013 "Kacper i Emma: Najlepsi przyjaciele" the venue bills (review page: the 2013 film)
    val kacper = listing(KinoMuza, "Kacper i Emma – najlepsi przyjaciele Edukacja Młode Horyzonty")
    val friends = film("Najlepsi przyjaciele", 2026, "X")
    val casper  = film("Kacper i Emma: Najlepsi przyjaciele", 2013, "Arne Lindtner Næss")
    // the films' spans in the billing, as the agreement reads them
    def namedWithinAnother(listings: Seq[Listing], films: Seq[Film], others: Seq[Seq[Film]]) =
      Agreement.namedWithinAnother(Agreement.billedSpans(listings, films), others.map(Agreement.billedSpans(listings, _)))
    namedWithinAnother(Seq(kacper), Seq(friends), Seq(Seq(casper), Seq(friends))) shouldBe true
    namedWithinAnother(Seq(kacper), Seq(casper), Seq(Seq(casper), Seq(friends))) shouldBe false
    namedWithinAnother(Seq(kacper), Seq(friends), Seq(Seq(friends))) shouldBe false
    // a title only an article longer is the same name: US "THE BRIDE OF FRANKENSTEIN" names Whale's "Bride of Frankenstein"
    val bride = listing(KinoMuza, "THE BRIDE OF FRANKENSTEIN")
    val whale = film("Bride of Frankenstein", 1935, "James Whale")
    thePoint {
      namedWithinAnother(Seq(bride), Seq(whale), Seq(Seq(whale), Seq(film("The Bride of Frankenstein", 2026, "X")))) shouldBe false
    }
  }

  it should "name a film piece by piece, each of the film's pieces a run of the listing's at its place and one of them whole" in {
    // UK Showcase's "Paddington Bear: Winter Warmers" ×12, IMDb's "Paddington: Winter Warmers" (2025)
    val warmers = film("Paddington: Winter Warmers", 2025, "")
    Agreement.namesIt(listing(KinoMuza, "Paddington Bear: Winter Warmers"), Seq(warmers)) shouldBe true
    // a piece of three letters names nothing; no piece whole, no naming; pieces out of place, or more of them, neither
    Agreement.namesIt(listing(KinoMuza, "It Follows: Chapter Two"), Seq(film("It: Chapter Two", 2019, "Andy Muschietti"))) shouldBe false
    Agreement.namesIt(listing(KinoMuza, "Paddington Bear: Winter Warmers Live"), Seq(film("Paddington: Winter Specials", 2025, ""))) shouldBe false
    Agreement.namesIt(listing(KinoMuza, "Winter Warmers: Paddington Bear"), Seq(warmers)) shouldBe false
    Agreement.namesIt(listing(KinoMuza, "Paddington Bear: Winter Warmers: Live"), Seq(warmers)) shouldBe false
  }

  // ── namesakes the families' popularity picks over what the billing says (DE/PL recording 38355584482) ──────────────

  "A billing that says it shows a silent film" should "rule out a film of the sound era" in {
    // DE Union Filmtheater Friedrichshagen's "STUMMFILM MIT TOBIAS RANK:NOSFERATU", a silent screening with live music:
    // IMDb, Metacritic and RT take Eggers' 2024 "Nosferatu", Filmweb leans to it — Wikidata takes Murnau's 1922 film
    val eggers = SourceRecord(film("Nosferatu", 2024, "Robert Eggers", 132), Map("imdb" -> "tt5040012"))
    val murnau = SourceRecord(film("Nosferatu", 1922, "F. W. Murnau", 94), Map("imdb" -> "tt0013442"))
    val takers = Seq(VoterFamily.Imdb, VoterFamily.Metacritic, VoterFamily.RottenTomatoes).map(f => FamilyTook(FamilyPick(f, "1", eggers)))
    val wiki   = FamilyTook(FamilyPick(VoterFamily.Wiki, "Q151895", murnau))
    val lean   = FamilyVerdict(VoterFamily.Filmweb, None, Seq(eggers, murnau), leaning = Some(eggers))
    val silent = Seq(listing(KinoMuza, "STUMMFILM MIT TOBIAS RANK:NOSFERATU"))
    Agreement.agreed(silent, takers ++ Seq(wiki, lean)) shouldBe None
    Agreement.agreed(Seq(listing(KinoMuza, "NOSFERATU")), takers ++ Seq(lean)) should not be empty
    // the silent film itself, the families agreeing on it
    val murnauTakers = Seq(VoterFamily.Imdb, VoterFamily.Wiki, VoterFamily.Filmweb).map(f => FamilyTook(FamilyPick(f, "1", murnau)))
    thePoint {
      Agreement.agreed(silent, murnauTakers).map(_.record.film.year) shouldBe Some(Some(1922))
      Seq("Stummfilm mit Live-Musik: Metropolis", "Silent film with live score: Metropolis", "Kino nieme: Metropolis",
        "Film niemy z muzyką na żywo: Metropolis", "Cine mudo: Metropolis", "Ciné-concert, film muet : Metropolis").foreach { title =>
        withClue(title)(ListingShape.billsASilentFilm(listing(KinoMuza, title)) shouldBe true)
      }
      Seq("Metropolis", "Silent Night", "The Silent Twins", "Stumm", "Niemy świadek").foreach { title =>
        withClue(title)(ListingShape.billsASilentFilm(listing(KinoMuza, title)) shouldBe false)
      }
    }
  }

  "A billing that names the director of a namesake a family weighed" should "not take the namesake by another director" in {
    // DE Babylon (Mitte)'s "Hitchcock & Chabrol: Blood Relatives", a Chabrol series: IMDb, Filmweb, Metacritic and RT take
    // Noah Segan's 2022 "Blood Relatives"; Wikidata takes Chabrol's 1978 "Les liens de sang", which IMDb weighed too
    val segan   = SourceRecord(film("Blood Relatives", 2022, "Noah Segan", 88), Map("imdb" -> "tt21818188"))
    val chabrol = SourceRecord(film("Blood Relatives", 1978, "Claude Chabrol", 100).copy(originalTitle = Some("Les liens de sang")),
      Map("imdb" -> "tt0076313"))
    val takers  = Seq(VoterFamily.Filmweb, VoterFamily.Metacritic, VoterFamily.RottenTomatoes).map(f => FamilyTook(FamilyPick(f, "1", segan)))
    val imdb    = FamilyVerdict(VoterFamily.Imdb, Some(FamilyPick(VoterFamily.Imdb, "tt21818188", segan)), Seq(segan, chabrol))
    val wiki    = FamilyVerdict(VoterFamily.Wiki, Some(FamilyPick(VoterFamily.Wiki, "Q886823", chabrol)), Seq(chabrol))
    Agreement.agreed(Seq(listing(KinoMuza, "Hitchcock & Chabrol: Blood Relatives")), takers ++ Seq(imdb, wiki)) shouldBe None
    // the series' banner naming the director of the film the families take is the series' screening of it
    Agreement.agreed(Seq(listing(KinoMuza, "Noah Segan: Blood Relatives")), takers ++ Seq(imdb, wiki)) should not be empty
    Agreement.agreed(Seq(listing(KinoMuza, "Blood Relatives")), takers ++ Seq(imdb, wiki)) should not be empty
  }

  "A venue synopsis that names the director of a namesake a family weighed" should "not take the namesake by another director" in {
    // UK Southsea's "Unrest": its synopsis follows Jennifer Brea, director of the 2017 documentary; Wikidata and IMDb take
    // Ipson's 2006 horror, IMDb weighing Brea's film beside it
    val ipson  = SourceRecord(film("Unrest", 2006, "Jason Todd Ipson", 88), Map("imdb" -> "tt0453533"))
    val brea   = SourceRecord(film("Unrest", 2017, "Jennifer Brea", 97), Map("imdb" -> "tt3268850"))
    val takers = Seq(VoterFamily.Wiki, VoterFamily.RottenTomatoes).map(f => FamilyTook(FamilyPick(f, "1", ipson)))
    val imdb   = FamilyVerdict(VoterFamily.Imdb, Some(FamilyPick(VoterFamily.Imdb, "tt0453533", ipson)), Seq(ipson, brea))
    def billed(synopsis: String) = listing(KinoMuza, "Unrest").copy(names = VenueNames.of(Seq(synopsis)))
    Agreement.agreed(Seq(billed("When Harvard PhD student Jennifer Brea is struck down at 28 by a fever")), takers :+ imdb) shouldBe None
    // a synopsis naming the taken film's own director, or only a namesake director's surname, says nothing against it
    Agreement.agreed(Seq(billed("Jason Todd Ipson's horror; Jennifer Brea is not in it")), takers :+ imdb) should not be empty
    Agreement.agreed(Seq(billed("A student named Brea works in the morgue")), takers :+ imdb) should not be empty
  }
}

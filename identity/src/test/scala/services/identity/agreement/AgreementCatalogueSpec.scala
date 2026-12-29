package services.identity.agreement

import services.identity.ModelResolution
import services.identity.{FilmTable, IdentityLookups, NoFilmLookups, PagedLookups}
import services.identity.measures.{Listing, ResolverDecision}
import services.identity.measures.Film
import services.identity.vocabulary.{Answer, CatalogueAnswers, CatalogueHit, CatalogueId, CatalogueQuestion, DetailFacts, Question, VoterFamily}
import models.{ImdbId, Kinoteka, Multikino, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer
import ratchets.testsupport.ThePoint.thePoint

/** A listing's own catalogue id — the venue's exact naming of its film in another film database — on the agreement's way
 *  to the projection: a cluster nothing else took takes the film the id maps to, unless the listing's own year or director
 *  contradicts it or its ids name two films; a mapping not asked yet holds the cluster as the model left it and is
 *  asked for. */
class AgreementCatalogueSpec extends AnyFlatSpec with Matchers {
  private val normalizer = SingleCountryNormalizer.titleNormalizer
  /** TMDB's search, each title's most popular hit the film these specs' catalogue ids name. */
  private val table      = new FilmTable(Seq(
    FilmTable.F(1318829, "Fantasy", 2025, "Kukla Kesterović", 99),
    FilmTable.F(31506, "Die Nibelungen - Teil 1: Siegfried", 1924, "Fritz Lang", 143, popularity = 2.31),
    FilmTable.F(1445025, "Dann passiert das Leben", 2025, "Neele Vollmar", 100)), normalizer)

  private val fantasy = CatalogueId("webedia", "325279")
  /** Wikidata's record of the 2025 "Fantasy", by its item. */
  private val fantasyItem = SourceRecord(Film("Fantasy", None, Nil, Some(2025), None, Some(Seq("Kukla Kesting")), None),
    Map("wikidata" -> "Q135441923", "tmdb" -> "1318829", "imdb" -> "tt36112899"))
  private val fantasyHit = CatalogueHit(Some("Q135441923"), Some(TmdbId(1318829)), Some(ImdbId("tt36112899")), "Wikidata P1265")

  private def listing(year: Option[Int] = Some(2025), director: Option[String] = None, ids: Seq[CatalogueId] = Seq(fantasy),
                      page: Option[String] = None): Listing =
    FilmTable.listing(Multikino, "Fantasy", year, director).copy(catalogueIds = ids, page = page)

  private final class HeldCatalogue(pages: Map[String, Seq[CatalogueId]], hits: Map[CatalogueId, Seq[CatalogueHit]]) extends CatalogueAnswers {
    def linked(page: String): Answer[Seq[CatalogueId]]    = pages.get(page).fold[Answer[Seq[CatalogueId]]](Answer.Unknown)(Answer.Known(_))
    def mapped(id: CatalogueId): Answer[Seq[CatalogueHit]] = hits.get(id).fold[Answer[Seq[CatalogueHit]]](Answer.Unknown)(Answer.Known(_))
  }

  private def families(wiki: Map[String, SourceRecord] = Map("Q135441923" -> fantasyItem), imdb: Map[String, SourceRecord] = Map.empty) =
    VoterFamily.values.map(family => family -> new HeldFamilyAnswers(family, family match {
      case VoterFamily.Wiki => wiki
      case VoterFamily.Imdb => imdb
      case _                => Map.empty
    })).toMap[VoterFamily, FamilyAnswers]

  private def resolutionOf(cluster: Listing*) = ModelResolution.of(ResolverDecision(cluster.map(_.key), None, 0.4, ResolverDecision.Basis.BelowThreshold, Nil)())

  /** TMDB's find of the IMDb ids these specs name. */
  private val finds: ImdbId => Answer[Option[TmdbId]] =
    Map(ImdbId("tt36112899") -> TmdbId(1318829), ImdbId("tt0015175") -> TmdbId(31506), ImdbId("tt37150957") -> TmdbId(1445025)).get.andThen(Answer.Known(_))

  private def stage(catalogue: CatalogueAnswers, fams: Map[VoterFamily, FamilyAnswers] = families(), tmdbOf: ImdbId => Answer[Option[TmdbId]] = finds,
                    ask: Set[Question] => Unit = _ => (), venues: IdentityLookups = table) =
    PinnedStage(fams, venues, new InMemoryAgreementVerdicts, tmdbOf = tmdbOf, ask = ask, tmdb = Some(table), catalogue = catalogue)

  private def decided(stage: AgreementStage, cluster: Listing*) = stage.apply(resolutionOf(cluster*), cluster.map(l => l.key -> l).toMap.get, version = 1).decisions.head

  "an unmatched cluster's catalogue id" should "take the TMDB film it maps to, saying which id and which property" in {
    val l = listing()
    val d = decided(stage(new HeldCatalogue(Map.empty, Map(fantasy -> Seq(fantasyHit)))), l)
    (d.film, d.basis) shouldBe ((Some(TmdbId(1318829)), ResolverDecision.Basis.Catalogue))
    d.explanation.last shouldBe "catalogue id webedia:325279 → TMDB 1318829 via Wikidata P1265 (Q135441923) 'Fantasy' (2025)"
  }

  it should "take none when the venue's own year or director contradicts the record it maps to" in {
    // a Letterboxd id, as a venue's own film page links it: the venue states the year and director beside it
    val linked = CatalogueId("letterboxd", "fantasy-2025")
    val held   = new HeldCatalogue(Map.empty, Map(linked -> Seq(fantasyHit)))
    decided(stage(held), listing(ids = Seq(linked))).film shouldBe Some(TmdbId(1318829))
    decided(stage(held), listing(year = Some(2019), ids = Seq(linked))).film shouldBe None
    decided(stage(held), listing(director = Some("Wes Anderson"), ids = Seq(linked))).film shouldBe None
  }

  "a feed's catalogue id" should "take none on the facts the feed copied from its own entry, when the title picks another film" in {
    // DE Roxy Kitzingen "To The Bone": Filmstarts' feed links 227420, Erin Li's 2014 short, and copies its year, director
    // and 8 minutes onto the listing; the venue's own page bills Noxon's 2017 feature, which TMDB's search of the title
    // picks. The copied facts agree with the short's record — they were copied from it — and confirm nothing.
    val bone  = CatalogueId("webedia", "227420")
    val short = SourceRecord(Film("To the Bone", None, Nil, Some(2014), Some(8), Some(Seq("Erin Li")), None),
      Map("wikidata" -> "Q1", "tmdb" -> "900665", "imdb" -> "tt3249100"))
    val held  = new HeldCatalogue(Map.empty, Map(bone -> Seq(CatalogueHit(Some("Q1"), Some(TmdbId(900665)), Some(ImdbId("tt3249100")), "Wikidata P8531"))))
    val l     = FilmTable.listing(Multikino, "To The Bone", Some(2014), Some("Erin Li"), Some(8)).copy(catalogueIds = Seq(bone))
    val tmdb  = new FilmTable(Seq(FilmTable.F(424, "To the Bone", 2017, "Marti Noxon", 107, popularity = 5.06),
      FilmTable.F(900665, "To the Bone", 2014, "Erin Li", 8, popularity = 0.3)), normalizer)
    def bones(film: Int) = PinnedStage(families(wiki = Map("Q1" -> short)), table, new InMemoryAgreementVerdicts, tmdbOf = Map(ImdbId("tt3249100") -> TmdbId(film)).get.andThen(Answer.Known(_)), tmdb = Some(tmdb), catalogue = held)
    val d = decided(bones(900665), l)
    withClue(s"${d.basis} ${d.explanation}")(d.film shouldBe None)
    // the title's own pick, though, is corroborated by TMDB's search of it, which no feed's facts enter
    decided(bones(424), l).film shouldBe Some(TmdbId(424))
  }

  it should "take the film a venue's own facts credit, though no title search picks it" in {
    val held = new HeldCatalogue(Map.empty, Map(fantasy -> Seq(fantasyHit)))
    val none = new FilmTable(Nil, normalizer)
    def taken(listings: Seq[Listing]) = {
      val s = PinnedStage(families(), none, new InMemoryAgreementVerdicts, tmdbOf = finds, tmdb = Some(none), catalogue = held)
      val resolution = ModelResolution.of(ResolverDecision(listings.map(_.key), None, 0.4, ResolverDecision.Basis.BelowThreshold, Nil)())
      s.apply(resolution, listings.map(l => l.key -> l).toMap.get, version = 1).decisions.head.film
    }
    val fed = listing(director = Some("Kukla Kesting"))
    taken(Seq(fed)) shouldBe None
    taken(Seq(fed, FilmTable.listing(Kinoteka, "Fantasy", Some(2025), Some("Kukla Kesting")))) shouldBe Some(TmdbId(1318829))
  }

  it should "take none when its ids name two films, or the id maps to no film item" in {
    val other = CatalogueId("webedia", "1")
    val two   = new HeldCatalogue(Map.empty, Map(fantasy -> Seq(fantasyHit), other -> Seq(CatalogueHit(Some("Q1"), Some(TmdbId(7)), None, "Wikidata P1265"))))
    decided(stage(two, families(wiki = Map("Q135441923" -> fantasyItem, "Q1" -> fantasyItem))), listing(ids = Seq(fantasy, other))).film shouldBe None
    decided(stage(new HeldCatalogue(Map.empty, Map(fantasy -> Nil))), listing()).film shouldBe None
    decided(stage(new HeldCatalogue(Map.empty, Map(fantasy -> Seq(fantasyHit))), families(wiki = Map.empty)), listing()).film shouldBe None
  }

  it should "take the film TMDB's find names for the item's IMDb id, not a TMDB id Wikidata keeps for a record since deleted" in {
    // DE "Dann passiert das Leben": Wikidata's P4947 is 1517080, which TMDB no longer has; TMDB finds tt37150957 as 1445025
    val id   = CatalogueId("webedia", "1000007718")
    val item = SourceRecord(Film("Dann passiert das Leben", None, Nil, Some(2025), None, Some(Seq("Neele Vollmar")), None),
      Map("wikidata" -> "Q135779106"))
    val l = FilmTable.listing(Multikino, "Dann passiert das Leben", Some(2025)).copy(catalogueIds = Seq(id))
    decided(stage(new HeldCatalogue(Map.empty, Map(id -> Seq(CatalogueHit(Some("Q135779106"), Some(TmdbId(1517080)), Some(ImdbId("tt37150957")), "Wikidata P8531")))),
      families(wiki = Map("Q135779106" -> item))), l).film shouldBe Some(TmdbId(1445025))
  }

  it should "take none when the venue's own page contradicts the record its link names, though the listing states nothing" in {
    // PL Kinoteka "Czarne zombie": its page credits Bedward's 2026 "Black Zombie" and links Corman's 1963 "X" on IMDb
    val page = "https://kinoteka.pl/film/czarne-zombie-splatfilmfest/"
    val tt   = CatalogueId("imdb", "tt0057693")
    val x    = SourceRecord(Film("X: The Man with the X-Ray Eyes", None, Nil, Some(1963), None, Some(Seq("Roger Corman")), None))
    val l    = FilmTable.listing(Kinoteka, "Czarne zombie | Splat!FilmFest").copy(page = Some(page))
    val held = new HeldCatalogue(Map(page -> Seq(tt)), Map.empty)
    val fams = families(imdb = Map("tt0057693" -> x))
    val stated = PagedLookups.stating(NoFilmLookups)(_.page.flatMap(Map(page -> DetailFacts(Some(2026), Seq("Maya Annik Bedward"), Some(90), None)).get))
    decided(stage(held, fams, tmdbOf = _ => Answer.Known(Some(TmdbId(32569))), venues = stated), l).film shouldBe None
    decided(stage(held, fams, tmdbOf = _ => Answer.Known(Some(TmdbId(32569)))), l).film shouldBe Some(TmdbId(32569))   // what a page stating nothing leaves
  }

  it should "take none for a listing billing several works, but name a film whatever a stage work its title spells" in {
    val held = new HeldCatalogue(Map.empty, Map(fantasy -> Seq(fantasyHit)))
    decided(stage(held), listing().copy(title = "Fantasy + Wicked", rawTitle = "Fantasy + Wicked", cleanTitle = "Fantasy + Wicked")).film shouldBe None
    // DE "Die Nibelungen - Teil 1: Siegfried": Lang's 1924 film by its Filmstarts id, though a search reads Wagner's opera
    val siegfried = CatalogueId("webedia", "49986")
    val lang = SourceRecord(Film("Die Nibelungen: Siegfried", None, Nil, Some(1924), None, Some(Seq("Fritz Lang")), None),
      Map("wikidata" -> "Q18341272"))
    val l = FilmTable.listing(Multikino, "Die Nibelungen - Teil 1: Siegfried", Some(1924), Some("Fritz Lang")).copy(catalogueIds = Seq(siegfried))
    thePoint {
      decided(stage(new HeldCatalogue(Map.empty, Map(siegfried -> Seq(CatalogueHit(Some("Q18341272"), Some(TmdbId(31506)), Some(ImdbId("tt0015175")), "Wikidata P1265")))),
        families(wiki = Map("Q18341272" -> lang))), l).film shouldBe Some(TmdbId(31506))
    }
  }

  it should "hold the cluster while its id is not mapped yet, and hand the id to the queue" in {
    val handed = scala.collection.mutable.ArrayBuffer.empty[Set[Question]]
    val s      = stage(new HeldCatalogue(Map.empty, Map.empty), ask = handed += _)
    decided(s, listing()).film shouldBe None
    s.wanted.collect { case Question.Catalogue(q) => q } shouldBe Set(CatalogueQuestion.Id(fantasy))
    handed.flatten.collect { case Question.Catalogue(q) => q }.toSet shouldBe Set(CatalogueQuestion.Id(fantasy))
  }

  "a catalogue id the venue's page links" should "map through the page's own read, an IMDb id through TMDB's find of it" in {
    val page = "https://kinoteka.pl/film/the-taxidermist/"
    val tt   = CatalogueId("imdb", "tt40381362")
    val l    = FilmTable.listing(Kinoteka, "The Taxidermist | Splat!FilmFest").copy(page = Some(page))
    val taxidermist = SourceRecord(Film("The Taxidermist", None, Nil, Some(2025), None, Some(Seq("Paulo Nascimento")), None),
      Map("imdb" -> "tt40381362"))
    val waiting = stage(new HeldCatalogue(Map.empty, Map.empty))
    decided(waiting, l).film shouldBe None
    waiting.wanted.collect { case Question.Catalogue(q) => q } shouldBe Set(CatalogueQuestion.Page(page))
    val d = decided(stage(new HeldCatalogue(Map(page -> Seq(tt)), Map.empty), families(imdb = Map("tt40381362" -> taxidermist)),
      tmdbOf = Map(ImdbId("tt40381362") -> TmdbId(1686904)).get.andThen(Answer.Known(_))), l)
    thePoint {
      (d.film, d.basis) shouldBe ((Some(TmdbId(1686904)), ResolverDecision.Basis.Catalogue))
      d.explanation.last shouldBe "catalogue id imdb:tt40381362 (linked from the venue's page) → TMDB 1686904 via TMDB's find 'The Taxidermist' (2025)"
    }
  }

  "a catalogue film TMDB holds no record of" should "stand on its Wikidata item — a feed's only where a venue's own facts credit it" in {
    val linked = CatalogueId("letterboxd", "mein-neues-altes-ich")
    val fed    = CatalogueId("webedia", "1000032825")
    val item   = SourceRecord(Film("Mein neues altes Ich", None, Nil, Some(2025), None, None, None), Map("wikidata" -> "Q138644118"))
    val hit    = Seq(CatalogueHit(Some("Q138644118"), None, None, "Wikidata P8531"))
    def taken(id: CatalogueId) = decided(stage(new HeldCatalogue(Map.empty, Map(id -> hit)), families(wiki = Map("Q138644118" -> item))),
      FilmTable.listing(Multikino, "Mein neues altes Ich", Some(2025)).copy(catalogueIds = Seq(id)))
    val d = taken(linked)
    (d.film, d.basis, d.fallback.map(f => (f.source, f.id))) shouldBe ((None, ResolverDecision.Basis.Catalogue, Some(("wikidata", "Q138644118"))))
    // no TMDB film for a title search to pick, no venue stating a fact: nothing but the feed's own word
    taken(fed).fallback shouldBe None
  }

  // The one settle rule: a catalogue id whose mapping was attempted and not answered names nothing — the cluster decided on
  // the rest — and is asked still; its mapping, filed, is read.
  it should "decide without a catalogue id once its mapping was attempted, and read the mapping once it is filed" in {
    val other   = CatalogueId("letterboxd", "fantasy-other")
    var hits    = Map(fantasy -> Seq(fantasyHit))
    var failed  = false
    val catalogue = new CatalogueAnswers {
      def linked(page: String): Answer[Seq[CatalogueId]]    = Answer.Known(Nil)
      def mapped(id: CatalogueId): Answer[Seq[CatalogueHit]] = hits.get(id).fold[Answer[Seq[CatalogueHit]]](Answer.Unknown)(Answer.Known(_))
    }
    val s = PinnedStage(families(), table, new InMemoryAgreementVerdicts, tmdbOf = finds, tmdb = Some(table), catalogue = catalogue, attempted = { case Question.Catalogue(CatalogueQuestion.Id(`other`)) => failed; case _ => false })
    val l = listing(ids = Seq(fantasy, other))
    def decidedAt(version: Long) = s.apply(resolutionOf(l), Map(l.key -> l).get, version).decisions.head
    decidedAt(1).film shouldBe None                                       // the other id never mapped: held
    failed = true
    decidedAt(1).film shouldBe Some(TmdbId(1318829))                              // its mapping failed: taken on the id that mapped
    s.wanted should contain (Question.Catalogue(CatalogueQuestion.Id(other)))
    hits = hits + (other -> Seq(CatalogueHit(Some("Q2"), Some(TmdbId(31506)), None, "Letterboxd")))   // it names another film:
    thePoint {
      decidedAt(2).film shouldBe None                                       // two films named, none taken
    }
  }

  "A cluster's catalogue ids" should "be named over the answers read before deciding, in rounds: a page's links, then the ids they link" in {
    val page  = "https://kinoteka.pl/film/fantasy/"
    val inner = new HeldCatalogue(Map(page -> Seq(fantasy)), Map(fantasy -> Seq(fantasyHit)))
    val reads = scala.collection.mutable.ArrayBuffer.empty[String]
    val counted = new CatalogueAnswers {
      def linked(at: String): Answer[Seq[CatalogueId]]        = { reads += s"linked $at"; inner.linked(at) }
      def mapped(id: CatalogueId): Answer[Seq[CatalogueHit]] = { reads += s"mapped ${id.id}"; inner.mapped(id) }
    }
    val asked = scala.collection.mutable.Set.empty[Question]
    Catalogue.named(Seq(listing(ids = Nil, page = Some(page))), counted, asked).answered.flatten.map(_.hit) shouldBe Some(fantasyHit)
    reads.toSeq shouldBe Seq(s"linked $page", "mapped 325279")
    asked shouldBe empty
    // the decision reads no source: over nothing read yet, its first round ends at the page
    val unread = the[HeldAnswers.Unheld] thrownBy HeldAnswers.decided[CatalogueKeys.CatalogueKey[?], Answer[Option[Catalogue.Named]]](
      key => throw HeldAnswers.Unheld(Seq(key)))(held => Catalogue.namedIn(Seq(listing(ids = Nil, page = Some(page))), new CatalogueKeys.Held(held), asked, _ => false))
    thePoint {
      unread.keys shouldBe Seq(CatalogueKeys.Linked(page))
    }
  }

  // ── what a take asks for, and what it leaves alone ──────────────────────────────────────────

  private val unmapped = new HeldCatalogue(Map.empty, Map.empty)
  private val noFilms = new FilmTable(Nil, normalizer)
  /** The catalogue questions a stage asks over `listings` on nothing held, and the film it takes. */
  private def asking(listings: Seq[Listing], tmdb: FilmTable = noFilms): Set[CatalogueQuestion] = {
    val s = PinnedStage(families(), table, new InMemoryAgreementVerdicts, tmdbOf = finds, tmdb = Some(tmdb), catalogue = unmapped)
    s.apply(ModelResolution.of(ResolverDecision(listings.map(_.key), None, 0.4, ResolverDecision.Basis.BelowThreshold, Nil)()), listings.map(l => l.key -> l).toMap.get, version = 1)
    s.wanted.collect { case Question.Catalogue(q) => q }
  }
  private def idQuestion(ids: CatalogueId*): Set[CatalogueQuestion] = ids.map(CatalogueQuestion.Id(_)).toSet
  private val letterboxd = CatalogueId("letterboxd", "fantasy-2025")

  "the film a cluster's ids name" should "be open while an id is not mapped, whatever the default says was attempted" in {
    val asked = scala.collection.mutable.Set.empty[Question]
    Catalogue.named(Seq(listing()), unmapped, asked) shouldBe Answer.Unknown
    asked shouldBe Set[Question](Question.Catalogue(CatalogueQuestion.Id(fantasy)))
  }

  it should "be named by the id whose hit names the item, where several ids map to one film" in {
    val feed = CatalogueId("webedia", "1")
    val held = new HeldCatalogue(Map.empty, Map(feed -> Seq(CatalogueHit(None, Some(TmdbId(5)), None, "Letterboxd")),
      letterboxd -> Seq(CatalogueHit(Some("Q1"), Some(TmdbId(5)), None, "Wikidata P1265"))))
    Catalogue.named(Seq(listing(ids = Seq(feed, letterboxd))), held, scala.collection.mutable.Set.empty).answered.flatten.map(_.id) shouldBe Some(letterboxd)
  }

  it should "be none where the hits name two items, though they name one TMDB film" in {
    val other = CatalogueId("webedia", "1")
    val held  = new HeldCatalogue(Map.empty, Map(fantasy -> Seq(CatalogueHit(Some("Q1"), Some(TmdbId(5)), None, "Wikidata P1265")),
      other -> Seq(CatalogueHit(Some("Q2"), Some(TmdbId(5)), None, "Wikidata P1265"))))
    Catalogue.named(Seq(listing(ids = Seq(fantasy, other))), held, scala.collection.mutable.Set.empty) shouldBe Answer.Known(None)
  }

  "a feed's ids that nothing could corroborate" should "ask no question: nothing to name a film by" in {
    asking(Seq(listing(year = None))) shouldBe Set.empty
    // a venue's id decides alone, as does one beside a feed's
    asking(Seq(listing(year = None, ids = Seq(letterboxd)))) shouldBe idQuestion(letterboxd)
    asking(Seq(listing(year = None, ids = Seq(fantasy, letterboxd)))) shouldBe idQuestion(fantasy, letterboxd)
  }

  it should "be asked about once a venue page, a venue's stated year or a title's pick could corroborate them" in {
    val page = "https://kinoteka.pl/film/fantasy/"
    asking(Seq(listing(year = None, page = Some(page)))) shouldBe Set(CatalogueQuestion.Page(page), CatalogueQuestion.Id(fantasy))
    asking(Seq(listing(year = None, page = Some(page)), FilmTable.listing(Kinoteka, "Fantasy").copy(catalogueIds = Seq(fantasy)))) shouldBe Set(CatalogueQuestion.Page(page), CatalogueQuestion.Id(fantasy))
    asking(Seq(listing(year = None), FilmTable.listing(Kinoteka, "Fantasy", Some(2025)))) shouldBe idQuestion(fantasy)
    asking(Seq(listing(year = None)), tmdb = table) shouldBe idQuestion(fantasy)
  }

  it should "leave an id no database maps out of the count" in {
    asking(Seq(listing(year = None, ids = Seq(fantasy, CatalogueId("imdb", "nm0000001"))))) shouldBe Set.empty
  }

  "a catalogue take" should "take none for a listing billing several works beside one that bills one" in {
    val held = new HeldCatalogue(Map.empty, Map(fantasy -> Seq(fantasyHit)))
    val s = stage(held)
    val several = FilmTable.listing(Multikino, "Fantasy DOUBLE BILL", Some(2025)).copy(catalogueIds = Seq(fantasy))
    decided(s, listing()).film shouldBe Some(TmdbId(1318829))
    decided(s, listing(), several).film shouldBe None
  }

  it should "take a film on a venue's id though a feed's beside it is corroborated by nothing" in {
    val held = new HeldCatalogue(Map.empty, Map(fantasy -> Seq(fantasyHit), letterboxd -> Seq(fantasyHit)))
    val s = PinnedStage(families(), noFilms, new InMemoryAgreementVerdicts, tmdbOf = finds, tmdb = Some(noFilms), catalogue = held)
    def taken(ids: Seq[CatalogueId]) = decided(s, listing(year = None, ids = ids)).film
    taken(Seq(fantasy, letterboxd)) shouldBe Some(TmdbId(1318829))
    taken(Seq(fantasy)) shouldBe None   // the feed's alone, no title search to pick the film, no venue stating a year
  }

  it should "take a feed's film with no TMDB record only where something corroborates it, a title's other pick not being that" in {
    val item = SourceRecord(Film("Fantasy", None, Nil, None, None, None, None), Map("wikidata" -> "Q9"))
    val held = new HeldCatalogue(Map.empty, Map(fantasy -> Seq(CatalogueHit(Some("Q9"), None, None, "Wikidata P8531"))))
    val s    = stage(held, families(wiki = Map("Q9" -> item)))
    decided(s, listing(year = None)).fallback shouldBe None
  }

  /** `billed`, decided where its catalogue id `linked` reads, by `hit`, to Wikidata's record `qid` titled `title` (2025). */
  private def viaWikidata(linked: CatalogueId, qid: String, title: String, hit: CatalogueHit, billed: services.identity.measures.Listing) = {
    val item = SourceRecord(Film(title, None, Nil, Some(2025), None, None, None), Map("wikidata" -> qid))
    decided(stage(new HeldCatalogue(Map.empty, Map(linked -> Seq(hit))), families(wiki = Map(qid -> item))), billed)
  }

  it should "name the record it stands on where TMDB holds none, in its explanation" in {
    val linked = CatalogueId("letterboxd", "mein-neues-altes-ich")
    val billed = FilmTable.listing(Multikino, "Mein neues altes Ich", Some(2025)).copy(catalogueIds = Seq(linked))
    viaWikidata(linked, "Q138644118", "Mein neues altes Ich", CatalogueHit(Some("Q138644118"), None, None, "Wikidata P8531"), billed).explanation.last shouldBe
      "catalogue id letterboxd:mein-neues-altes-ich → wikidata Q138644118 via Wikidata P8531 (Q138644118) 'Mein neues altes Ich' (2025)"
  }

  it should "take the TMDB film its hit names where no IMDb id, the hit's or the record's, is there to find it by" in {
    val linked = CatalogueId("letterboxd", "fantasy-2025")
    val d      = viaWikidata(linked, "Q7", "Fantasy", CatalogueHit(Some("Q7"), Some(TmdbId(1318829)), None, "Wikidata P1265"), listing(ids = Seq(linked)))
    (d.film, d.fallback) shouldBe ((Some(TmdbId(1318829)), None))
  }

  /** A Wikidata holding the one record and no title search finding it: only the catalogue take reads it. */
  private final class RecordOnly(record: Answer[Option[SourceRecord]], stale: Boolean) extends FamilyAnswers {
    def family: VoterFamily = VoterFamily.Wiki
    def titled(text: String): Answer[Seq[SourceHit]]     = Answer.Known(Nil)
    def directedBy(name: String): Answer[Seq[SourceHit]] = Answer.Known(Nil)
    def record(id: String): Answer[Option[SourceRecord]] = record
    override def fresh(question: String): Boolean        = !(stale && question == "record|Q135441923")
  }

  it should "ask for the record the catalogue's item names where it is not answered yet, or stale, and only then" in {
    val held = new HeldCatalogue(Map.empty, Map(fantasy -> Seq(fantasyHit)))
    def wanted(record: Answer[Option[SourceRecord]], stale: Boolean) = {
      val s = stage(held, families().updated(VoterFamily.Wiki, new RecordOnly(record, stale)))
      decided(s, listing())
      s.wanted.collect { case q: Question.Family => q }
    }
    val asked = Question.Family(VoterFamily.Wiki, "record|Q135441923")
    wanted(Answer.Known(Some(fantasyItem)), stale = false) shouldBe Set.empty
    wanted(Answer.Unknown, stale = false) shouldBe Set(asked)
    wanted(Answer.Known(Some(fantasyItem)), stale = true) shouldBe Set(asked)
  }
}

package services.identity

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/** The population property's reading ([[PopulationMonotonicity]]): what an A -> B -> A take is, and what an arrival chain
 *  is. The property itself runs over real families in the worker's `PopulationMonotonicitySpec`. */
class PopulationMonotonicityChainsSpec extends AnyFlatSpec with Matchers {
  import PopulationMonotonicity.returns
  private val normalizer = services.movies.SingleCountryNormalizer.titleNormalizer
  private val klondikeVenues = Seq(models.KinoMuza, models.Multikino)
  private val pair  = klondikeVenues.map(FilmTable.listing(_, "Klondike", Some(2022)))
  private def walk(corpus: services.identity.measures.Resolution, bounds: PopulationMonotonicity.WalkBounds) =
    PopulationMonotonicity.report(pair, table, normalizer, ResolveInputs.Unpinned, corpus, new tools.Stopwatch(() => 0L), bounds)
  private def flipOf(key: models.ListingKey, takes: String*) = PopulationMonotonicity.Flip(key, 0, takes.zipWithIndex.map { case (t, i) => (i + 1) -> Some(t) })
  private def shape(takes: String*) = flipOf(FilmTable.listing(models.KinoMuza, "T").key, takes*).shape
  private val table = new FilmTable(Seq(FilmTable.F(1, "Klondike", 2022, "Maryna Er Gorbach", 100)), normalizer)

  "A take sequence" should "go back to a value it left only as A -> B -> A, Pending steps skipped and repeats collapsed" in {
    returns(Seq(Some("tmdb:1"), Some("tmdb:2"), Some("tmdb:1"))) shouldBe true
    returns(Seq(Some("tmdb:1"), Some("none"), Some("tmdb:1"))) shouldBe true                // Torrington
    returns(Seq(Some("none"), Some("tmdb:1"), Some("none"), Some("tmdb:1"))) shouldBe true  // Keswick
    returns(Seq(Some("tmdb:1"), None, Some("tmdb:1"))) shouldBe false                       // Pending is no take
    returns(Seq(Some("tmdb:1"), Some("tmdb:1"), Some("tmdb:2"))) shouldBe false             // refined once
    returns(Seq(Some("tmdb:1"), Some("none"))) shouldBe false                               // dropped to none, never back
  }

  "A flip" should "name its shape by the value it went back to" in {
    shape("tmdb:1", "tmdb:2", "tmdb:1") shouldBe "film-film-film"
    shape("tmdb:1", "none", "tmdb:1") shouldBe "film-none-film"
    shape("none", "tmdb:1", "none") shouldBe "none-film-none"
  }

  "The lattice" should "find an A -> B -> A take along some arrival order, and none for a take that only refines" in {
    // three listings, the walked one index 0: the film alone, none beside listing 1, the film again with all three (Buddies)
    def buddies(m: Int): Option[String] = m match {
      case 0x1 => Some("tmdb:1")
      case 0x3 => Some("none")
      case 0x7 => Some("tmdb:1")
      case _   => None
    }
    PopulationMonotonicity.latticeFlip(3, 0, buddies) shouldBe Some(Seq(0x1 -> "tmdb:1", 0x3 -> "none", 0x7 -> "tmdb:1"))
    // none alone, the film once any sibling arrived: refined, never back
    PopulationMonotonicity.latticeFlip(3, 0, m => Some(if m == 0x1 then "none" else "tmdb:1")) shouldBe None
    // two incomparable subsets taking apart is no arrival flip: {0,1} none, {0,2} the film, the rest Pending
    PopulationMonotonicity.latticeFlip(3, 0, { case 0x3 => Some("none"); case 0x5 => Some("tmdb:1"); case _ => None }) shouldBe None
    PopulationMonotonicity.subsets(3) shouldBe Seq(0, 1, 2, 4, 3, 5, 6, 7)
  }

  "An arrival chain" should "be nested prefixes ending in the whole population, at most the steps asked" in {
    val listings = (1 to 10).map(i => FilmTable.listing(models.KinoMuza, s"Title $i"))
    PopulationMonotonicity.chains(listings, 7L, 3, 4).foreach { chain =>
      chain.size should be <= 4
      chain.last.map(_.key).toSet shouldBe listings.map(_.key).toSet
      chain.sliding(2).foreach { case Seq(a, b) => b.take(a.size) shouldBe a; case _ => succeed }
    }
    PopulationMonotonicity.chains(listings.take(3), 7L, 2, 8).foreach(_.map(_.size) shouldBe Seq(1, 2, 3))
  }

  "The corpus report" should "count each listing whose whole-family take differs from the corpus's once, however many chains end in it" in {
    // the corpus resolved without the film: both listings take none there, the film when the family is walked
    val corpus = IdentityResolver.resolve(pair, new FilmTable(Nil, normalizer), normalizer, ResolveInputs.Unpinned)
    val report = walk(corpus, PopulationMonotonicity.WalkBounds(count = 4))
    report.walked shouldBe 1
    report.apart shouldBe 2
  }

  "The families a report walks" should "hold two listings or more, one focused, in family order, none for a listing no family holds" in {
    val Seq(a1, a2, b1, b2, c1, d1, d2) = Seq("A", "B", "C", "D", "E", "F", "G").map(t => FilmTable.listing(models.KinoMuza, t))
    val familyOf = Map(a1.key -> 9, a2.key -> 9, b1.key -> 2, b2.key -> 2, c1.key -> 5, d1.key -> 7)
    PopulationMonotonicity.multiListingFamilies(Seq(a1, a2, b1, b2, c1, d1, d2), familyOf, _ => true).map(f => f._1 -> f._2.map(_.key).toSet) shouldBe
      Seq(2 -> Set(b1.key, b2.key), 9 -> Set(a1.key, a2.key))
    PopulationMonotonicity.multiListingFamilies(Seq(a1, a2, b1, b2), familyOf, _ == a1.key).map(_._1) shouldBe Seq(9)
  }

  "A flip's path" should "list each decided take once with the prefix size it was first taken at, Pending steps left out" in {
    val flip = PopulationMonotonicity.Flip(FilmTable.listing(models.KinoMuza, "T").key, 0,
      Seq(1 -> Some("tmdb:1"), 2 -> None, 3 -> Some("tmdb:1"), 4 -> Some("none"), 5 -> Some("tmdb:1")))
    flip.path shouldBe "tmdb:1@1 -> none@4 -> tmdb:1@5"
    flip.copy(takes = Nil).path shouldBe ""
  }

  "A flip's shape" should "read the value it went back to, not the first value it ever held" in {
    shape("none", "tmdb:1", "tmdb:2", "tmdb:1") shouldBe "film-none-film"
    shape("none", "tmdb:1") shouldBe "film-none-film"
  }

  "The subsets of a population" should "be refused past twenty listings, naming the count" in {
    the[IllegalArgumentException] thrownBy PopulationMonotonicity.subsets(21) should have message "requirement failed: 21 listings: too many to walk every subset"
    PopulationMonotonicity.subsets(20) should have size (1 << 20)
  }

  "A report" should "read its figures off the families that flipped and the contested listings taking a film" in {
    import PopulationMonotonicity.{FamilyFlips, Report}
    val Seq(a, b, c) = Seq("A", "B", "C").map(t => FilmTable.listing(models.KinoMuza, t).key)
    def flip(key: models.ListingKey, takes: String*) = flipOf(key, takes*)
    val film   = flip(a, "tmdb:1", "tmdb:2", "tmdb:1")
    val none   = flip(b, "none", "tmdb:1", "none")
    val report = Report(5, 3, 1, 2, 12.4, Seq(FamilyFlips("A", 3, Seq(film, none, film.copy(chain = 1)), Set(b)), FamilyFlips("C", 2, Seq(flip(c, "tmdb:1", "none", "tmdb:1")), Set(c))), 1,
      Seq((a, Some("tmdb:1"), Map.empty), (b, Some("none"), Map.empty), (c, Some("tmdb:2"), Map.empty), (c, None, Map.empty)))
    report.flips should have size 4
    report.listingsFlipped shouldBe 3
    report.bareFlipped shouldBe 2
    report.byShape shouldBe Map("film-film-film" -> 1, "none-film-none" -> 1, "film-none-film" -> 1)
    report.contestedTaking shouldBe 2
    report.line("pl") shouldBe "kind=identity.population_flips country=pl families=5 walked=3 too_large=1 out_of_time=2 families_flipped=2 listings_flipped=3 " +
      "bare_flipped=2 shape_film-film-film=1 shape_film-none-film=1 shape_none-film-none=1 a3_apart=1 contested_bare=4 contested_bare_taking=2 seconds=12"
  }

  "The families a report walks" should "include one of three listings" in {
    val Seq(a, b, c) = Seq("A", "B", "C").map(t => FilmTable.listing(models.KinoMuza, t))
    PopulationMonotonicity.multiListingFamilies(Seq(a, b, c), Map(a.key -> 1, b.key -> 1, c.key -> 1), _ => true).map(_._2.size) shouldBe Seq(3)
  }

  "The corpus report" should "count no listing apart, and no family flipped, when the corpus took what the walk takes; walk none once its budget is spent" in {
    val corpus = IdentityResolver.resolve(pair, table, normalizer, ResolveInputs.Unpinned)
    val report = walk(corpus, PopulationMonotonicity.WalkBounds())
    report.walked shouldBe 1
    report.apart shouldBe 0
    report.flipped shouldBe empty
    val spent = walk(corpus, PopulationMonotonicity.WalkBounds(budgetSeconds = 0))
    spent.walked shouldBe 0
    spent.outOfTime shouldBe 1
  }

  "The corpus report" should "walk a family of up to its largest walked size, and count a bigger one as too large" in {
    val corpus = IdentityResolver.resolve(pair, table, normalizer, ResolveInputs.Unpinned)
    val fits   = walk(corpus, PopulationMonotonicity.WalkBounds(maxFamily = 2))
    (fits.walked, fits.tooLarge) shouldBe (1, 0)
    val large  = walk(corpus, PopulationMonotonicity.WalkBounds(maxFamily = 1))
    (large.families, large.walked, large.tooLarge) shouldBe (1, 0, 1)
  }

  "A family's flips" should "be titled by its lead, name its bare members, and be none when none was found" in {
    import PopulationMonotonicity.FamilyFlips
    val bare    = FilmTable.listing(models.KinoMuza, "Klondike Bare")
    val unknown = FilmTable.listing(models.Multikino, "Klondike II")
    val members = pair :+ bare :+ unknown
    val nodeOf  = PopulationMonotonicity.Subsets.of(pair :+ bare, table, normalizer, ResolveInputs.Unpinned).generation.nodeOfListing
    val found   = Seq(flipOf(bare.key, "tmdb:1", "none", "tmdb:1"))
    // the dated billings publish a year, the bare one nothing; a member no node holds is not read as bare
    FamilyFlips.of(pair.head, members, found, nodeOf) shouldBe Some(FamilyFlips(pair.head.rawTitle, 4, found, Set(bare.key)))
    FamilyFlips.of(pair.head, members, Nil, nodeOf) shouldBe None
  }

  "The corpus with listings absent" should "drop them from their title's group and reach, leave the other titles, and stay itself when none is absent" in {
    val all    = pair :+ FilmTable.listing(models.KinoMuza, "Other", Some(2020))
    val generation = PopulationMonotonicity.Subsets.of(all, table, normalizer, ResolveInputs.Unpinned).generation
    val index  = new PopulationMonotonicity.Without.Index(generation)
    val whole  = generation.context
    index(whole, Set.empty) should be theSameInstanceAs whole
    val klondike = generation.nodeOfListing(pair.head.key)
    val other    = generation.nodeOfListing(all(2).key)
    val titleKlondike = CorpusContext.titleOf(klondike)
    val titleOther    = CorpusContext.titleOf(other)
    val absent = index(whole, Set(pair.head.key))
    whole.titleGroup(titleKlondike).size shouldBe 2
    absent.titleGroup(titleKlondike).size shouldBe 1
    absent.titleGroup(titleOther) shouldBe whole.titleGroup(titleOther)
    absent.reachedBy(titleOther) shouldBe whole.reachedBy(titleOther)
    whole.reachedBy(titleKlondike).map(_._1) should contain(klondike.id)
    absent.reachedBy(titleKlondike).map(_._1) should not contain klondike.id
    absent.reachedBy(titleKlondike).map(_._1).toSet shouldBe Set(vocabulary.NodeId(pair(1).sortKey))
    index(whole, pair.map(_.key).toSet).reachedBy(titleKlondike) shouldBe empty
  }

  it should "read the corpus's learned facts, its candidates and its answers as the corpus holds them" in {
    import services.identity.measures.{BannerHouses, Listing}
    import services.identity.vocabulary.CandidateQuery
    val generation = PopulationMonotonicity.Subsets.of(pair, table, normalizer, ResolveInputs.Unpinned).generation
    val whole      = generation.context
    val evidence   = generation.nodeOfListing(pair.head.key).evidence
    val query      = CandidateQuery.Title("Klondike")
    val ranking    = Map("banner" -> Seq(BannerHouses.Contender("house", 2, 3)))
    // a corpus whose every learned fact answers something no empty default would
    val learned = new CorpusContext {
      def candidate(id: models.TmdbId): Option[services.identity.measures.Candidate] = whole.candidate(id)
      def houses: BannerHouses = whole.houses
      def houseRanking: Map[String, Seq[BannerHouses.Contender]] = ranking
      def titleGroup(key: String) = whole.titleGroup(key)
      def wholeTitle(sanitised: String): Boolean = true
      def segmentSpread(sanitised: String): Int = 7
      def reachedBy(key: String) = whole.reachedBy(key)
      def ranked(q: CandidateQuery): Option[Seq[models.TmdbId]] = Some(Seq(models.TmdbId(9)))
      override def evidenceOf(listing: Listing): Option[services.identity.measures.Evidence] = Some(evidence)
    }
    val absent = new PopulationMonotonicity.Without.Index(generation)(learned, Set(pair.head.key))
    whole.candidate(models.TmdbId(1)) should not be empty
    absent.candidate(models.TmdbId(1)) shouldBe whole.candidate(models.TmdbId(1))
    absent.houseRanking shouldBe ranking
    (absent.wholeTitle("x"), absent.segmentSpread("x"), absent.ranked(query)) shouldBe ((true, 7, Some(Seq(models.TmdbId(9)))))
    absent.evidenceOf(pair.head) shouldBe Some(evidence)
  }

  "The flips of a population" should "name each listing whose take went back along a chain, with its takes by prefix size" in {
    val Seq(a, b, c) = Seq("A", "B", "C").map(t => FilmTable.listing(models.KinoMuza, t))
    def resolve(prefix: Seq[services.identity.measures.Listing]) =
      prefix.map(_.key -> Some(if prefix.size == 2 then "tmdb:2" else "tmdb:1")).toMap
    val found = PopulationMonotonicity.flips(Seq(a, b, c), resolve, 1L, 10, 3)
    found should not be empty
    found.foreach { flip =>
      flip.takes.map(_._1) shouldBe flip.takes.map(_._1).sorted
      flip.takes.flatMap(_._2).distinct.size shouldBe 2
    }
    found.map(_.chain).toSet.subsetOf((0 until 10).toSet) shouldBe true
  }

  "A whole resolve's takes" should "name each listing's take, the film for a resolved pair" in {
    PopulationMonotonicity.wholeTakes(table, normalizer, ResolveInputs.Unpinned)(pair) shouldBe pair.map(_.key -> Some("tmdb:1")).toMap
  }
}

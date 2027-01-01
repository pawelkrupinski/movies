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
    val report = walk(corpus, PopulationMonotonicity.WalkBounds())
    report.walked shouldBe 1
    report.apart shouldBe 2
  }

  it should "list the corpus resolve's contested bare listings with the take each has there" in {
    val corpus    = IdentityResolver.resolve(pair, table, normalizer, ResolveInputs.Unpinned)
    val backed    = Map(models.TmdbId(1) -> Set(models.KinoMuza.displayName))
    val contested = walk(corpus.copy(contested = Map(pair.head.key -> backed)), PopulationMonotonicity.WalkBounds()).contested
    contested shouldBe Seq((pair.head.key, Some("tmdb:1"), backed))
  }

  "A whole resolve's takes" should "name every listing's take as the property reads it" in {
    PopulationMonotonicity.wholeTakes(table, normalizer, ResolveInputs.Unpinned)(pair) shouldBe pair.map(_.key -> Some("tmdb:1")).toMap
  }

  "The flips of a population" should "be the listings whose take goes back to a value it left along an arrival chain" in {
    val listings = Seq("A", "B", "C").map(FilmTable.listing(models.KinoMuza, _))
    // every prefix takes its film by its size: the first listing to arrive goes A (alone), B (with a sibling), A (all three)
    def resolve(prefix: Seq[services.identity.measures.Listing]): Map[models.ListingKey, Option[String]] =
      prefix.map(_.key -> Some(if prefix.size == 2 then "tmdb:2" else "tmdb:1")).toMap
    val found = PopulationMonotonicity.flips(listings, resolve, seed = 7L, count = 2, steps = 6)
    found.map(_.chain).sorted shouldBe Seq(0, 1)
    found.map(_.takes.map(_._1)).distinct shouldBe Seq(Seq(1, 2, 3)) // only the listing arriving first saw tmdb:1 before tmdb:2
  }

  "A family's flips" should "be none when none was found, else its lead's title, its size and the members publishing no fact of their own" in {
    val nodeOf = PopulationMonotonicity.Subsets.of(pair, table, normalizer, ResolveInputs.Unpinned).generation.nodeOfListing
    val found  = Seq(flipOf(pair.head.key, "tmdb:1", "none", "tmdb:1"))
    PopulationMonotonicity.FamilyFlips.of(pair.head, pair, Nil, nodeOf) shouldBe None
    PopulationMonotonicity.FamilyFlips.of(pair.head, pair, found, nodeOf) shouldBe
      Some(PopulationMonotonicity.FamilyFlips("Klondike", 2, found, Set.empty)) // both carry a year: each publishes a fact
    PopulationMonotonicity.FamilyFlips.of(pair.head, pair, found, Map.empty).map(_.bare) shouldBe Some(Set.empty)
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

  "A report" should "count the listings and bare listings flipped, group the flips by shape, and print its line" in {
    val Seq(a, b, c) = Seq("A", "B", "C").map(t => FilmTable.listing(models.KinoMuza, t).key)
    val back   = flipOf(a, "tmdb:1", "none", "tmdb:1")
    val refl   = flipOf(b, "none", "tmdb:1", "none")
    val again  = flipOf(c, "tmdb:2", "none", "tmdb:2")
    val report = PopulationMonotonicity.Report(families = 3, walked = 2, tooLarge = 1, outOfTime = 0, seconds = 1.4,
      flipped = Seq(PopulationMonotonicity.FamilyFlips("Klondike", 3, Seq(back, back.copy(chain = 1), refl, again), Set(a))), apart = 0,
      contested = Seq((a, Some("tmdb:1"), Map.empty), (b, Some(TakeFlips.NoFilm), Map.empty), (c, None, Map.empty)))
    report.flips.map(_._2) shouldBe Seq(back, back.copy(chain = 1), refl, again)
    (report.listingsFlipped, report.bareFlipped, report.contestedTaking) shouldBe ((3, 1, 1))
    report.byShape shouldBe Map("film-none-film" -> 2, "none-film-none" -> 1)
    report.line("pl") shouldBe "kind=identity.population_flips country=pl families=3 walked=2 too_large=1 out_of_time=0 " +
      "families_flipped=1 listings_flipped=3 bare_flipped=1 shape_film-none-film=2 shape_none-film-none=1 a3_apart=0 contested_bare=3 contested_bare_taking=1 seconds=1"
  }
}

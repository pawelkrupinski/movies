package services.identity

import models.{CinemaMovie, CinemaShowing, KinoApollo, KinoMuza, Movie, Showtime, SourceData}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint
import services.movies.SingleCountryNormalizer

/** The venue slot memo's bookkeeping ([[VenueSlotMemo]]): what a projection keeps for the next, under which keys, why a
 *  build was needed, and when the rows read are the rows listed ([[VenueSlots.readAsListed]]). */
class VenueSlotMemoSpec extends AnyFlatSpec with Matchers {
  private val start = java.time.LocalDateTime.of(2027, 3, 14, 18, 0)
  private def lean(title: String, at: models.Cinema = KinoMuza) = Seq((CinemaShowing(at, title.toLowerCase(java.util.Locale.ROOT)): models.Source) ->
    models.ShowtimesDigest.stripSlot(SourceData(title = Some(title), showtimes = Seq(Showtime(start, None)))))
  private val lalka = VenueSlotMemo.Key("Kino Muza", rows = 1, keys = 2, priors = 3, size = 1)
  private val obcy  = VenueSlotMemo.Key("Kino Apollo", rows = 4, keys = 5, priors = 6, size = 1)
  private val partOfTheCorpus = ProjectionScope(whole = false, Set.empty, Set.empty, Set.empty)

  "A slot built from rows read since they were listed" should "not be kept for the next projection" in {
    val memo = new VenueSlotMemo(7L)
    memo.store(lalka, lean("Lalka"), keep = false)
    memo.endTick() shouldBe (0, 1)
    memo.lookup(lalka) shouldBe None
  }

  "A slot kept as written" should "be found under its key and under the key its rows have once it is their prior slot" in {
    val memo    = new VenueSlotMemo(7L)
    val written = VenueSlotMemo.written(lalka, lean("Lalka"), 42L)
    written should not be lalka
    memo.store(lalka, lean("Lalka"), keep = true, writtenAs = Some(42L))
    memo.endTick()
    memo.lookup(lalka) shouldBe Some(lean("Lalka"))
    memo.lookup(written) shouldBe Some(lean("Lalka"))
    memo.endTick() shouldBe (2, 0)
  }

  "A memo's misses" should "say why each build was needed: other rows, other prior slots, or listings new to the venue" in {
    val memo = new VenueSlotMemo(7L)
    memo.lookup(lalka) shouldBe None
    memo.store(lalka, lean("Lalka"), keep = true)
    memo.endTick()
    memo.lastMisses() shouldBe (0, 0, 1)
    memo.lookup(lalka.copy(rows = 9)) shouldBe None
    memo.lookup(lalka.copy(rows = 8)) shouldBe None
    memo.lookup(lalka.copy(priors = 9)) shouldBe None
    memo.lookup(obcy) shouldBe None
    memo.lastMisses() shouldBe (2, 1, 1)
    memo.lastMisses() shouldBe (0, 0, 0)
  }

  "A projection of the whole corpus" should "keep only the slots it used, and one of part of it every other film's too" in {
    def projected(scope: ProjectionScope): VenueSlotMemo = {
      val memo = new VenueSlotMemo(7L)
      Seq(lalka, obcy).foreach(key => memo.lookup(key) shouldBe None)
      memo.store(lalka, lean("Lalka"), keep = true)
      memo.store(obcy, lean("Obcy", KinoApollo), keep = true)
      memo.endTick()
      // the next projection builds Lalka anew from other rows, and looks at no Obcy
      val rebuilt = lalka.copy(rows = 9)
      memo.lookup(rebuilt) shouldBe None
      memo.store(rebuilt, lean("Lalka 2"), keep = true)
      memo.endTick(scope)
      memo
    }
    val whole = projected(ProjectionScope.Whole)
    whole.lookup(obcy) shouldBe None
    whole.lookup(lalka.copy(rows = 9)) shouldBe Some(lean("Lalka 2"))
    val part = projected(partOfTheCorpus)
    part.lookup(obcy) shouldBe Some(lean("Obcy", KinoApollo))
    part.lookup(lalka) shouldBe None     // built anew from other rows: the old slot dropped
    part.lookup(lalka.copy(rows = 9)) shouldBe Some(lean("Lalka 2"))
  }

  "A slot's fingerprint" should "read the venue and the title each slot is shown under" in {
    val base = VenueSlotMemo.fingerprint(7L, lalka, lean("Lalka"))
    VenueSlotMemo.fingerprint(7L, lalka, Seq(lean("Lalka").map { case (_, slot) => (CinemaShowing(KinoMuza, "other"): models.Source) -> slot }*)) should not be base
    VenueSlotMemo.fingerprint(7L, lalka, Seq(lean("Lalka").map { case (_, slot) => (CinemaShowing(KinoApollo, "lalka"): models.Source) -> slot }*)) should not be base
    // a slot shown by a film database, not a venue, is named by its source
    val imdb = VenueSlotMemo.fingerprint(7L, lalka, Seq(lean("Lalka").map { case (_, slot) => (models.Imdb: models.Source) -> slot }*))
    imdb should not be base
    imdb should not be VenueSlotMemo.fingerprint(7L, lalka, Seq(lean("Lalka").map { case (_, slot) => (models.Tmdb: models.Source) -> slot }*))
  }

  // A restarted worker's memo is seeded with the fingerprints the last run kept (VenueSlotFingerprints): before its first
  // projection closes, a slot stored at the venue is reused only when it fingerprints as built from the very key looked up.
  "A seeded memo" should "reuse a stored slot only under the key it was recorded built from, and only under the same environment" in {
    val ran = new VenueSlotMemo(7L)
    ran.store(lalka, lean("Lalka"), keep = true)
    ran.endTick()
    def seeded(environment: Long) = { val memo = new VenueSlotMemo(environment); memo.seed(ran.fingerprints); memo }
    seeded(7L).lookup(obcy, Some(lean("Lalka"))) shouldBe None              // not what obcy's rows built
    val storedReads = new java.util.concurrent.atomic.AtomicInteger()
    seeded(8L).lookup(lalka, { storedReads.incrementAndGet(); Some(lean("Lalka")) }) shouldBe None   // another build of the slot code:
    storedReads.get shouldBe 0                                                                          // no stored slot even read
    thePoint { seeded(7L).lookup(lalka, Some(lean("Lalka"))) shouldBe Some(lean("Lalka")) }
  }

  "A worker's environment" should "be its slot code's build and its title rules: another country's rules another environment" in {
    val (pl, uk) = (SingleCountryNormalizer.titleNormalizer, services.titles.TitleNormalizer.forCountry(models.Country.UnitedKingdom))
    VenueSlotMemo.environment(pl) shouldBe VenueSlotMemo.environment(SingleCountryNormalizer.titleNormalizer)
    thePoint { VenueSlotMemo.environment(pl) should not be VenueSlotMemo.environment(uk) }
  }

  "An environment's mark" should "stay the number a running worker recorded beside its fingerprints" in {
    // recorded fingerprints outlive a deploy (VenueSlotFingerprints): a mark computed otherwise matches none of them
    VenueSlotMemo.mark(7L) shouldBe 7944742415912269658L
  }

  "The rows read for a venue" should "be the rows listed only when every listing's row and showtimes were read unchanged" in {
    val normalizer = SingleCountryNormalizer.titleNormalizer
    def row(title: String, at: Int) = CinemaMovie(Movie(title), KinoMuza, None, None, None, Nil, Nil, Seq(Showtime(start.plusHours(at), None)))
    val (lalkaRow, obcyRow) = (row("Lalka", 0), row("Obcy", 1))
    def listed(cm: CinemaMovie) = ProjectedListing.of(measures.Listing.of(KinoMuza, cm, normalizer), cm)
    def rows(cms: CinemaMovie*) = VenueSlots.VenueRows(cms.map(cm => measures.Listing.of(KinoMuza, cm, normalizer).key -> Seq(cm)).toMap)
    def readAsListed(listings: Seq[ProjectedListing], read: VenueSlots.VenueRows) = VenueSlots.readAsListed(KinoMuza, listings, read, normalizer)
    readAsListed(Seq(listed(lalkaRow), listed(obcyRow)), rows(lalkaRow, obcyRow)) shouldBe true
    // a re-scrape moved Obcy's showtimes only, or its row only
    readAsListed(Seq(listed(lalkaRow), listed(obcyRow)), rows(lalkaRow, obcyRow.copy(showtimes = lalkaRow.showtimes))) shouldBe false
    readAsListed(Seq(listed(lalkaRow), listed(obcyRow).copy(row = 0)), rows(lalkaRow, obcyRow)) shouldBe false
    // a listing whose rows were not read at all
    readAsListed(Seq(listed(lalkaRow), listed(obcyRow)), rows(lalkaRow)) shouldBe false
    readAsListed(Nil, rows(lalkaRow)) shouldBe true
  }
}

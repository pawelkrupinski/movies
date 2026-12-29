package services.identity

import models.{FilmId, Helios, ListingKey, Movie, CinemaMovie, MovieRecord, Multikino, Showtime, SourceData, StoredMovieRecord, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.{Listing, ResolverDecision}
import services.movies.SingleCountryNormalizer

import java.time.LocalDateTime
import ratchets.testsupport.ThePoint.thePoint

/** What the index kept between projections says of what it was told: a listing and its slot, the take before, a stored
 *  film changed only in its title, and a listing a write placed beside one it joined. */
class LiveProjectionIndexReadsSpec extends AnyFlatSpec with Matchers {
  private val SpecYear   = tools.SpecClock.latestTitleYear.value
  private val normalizer = SingleCountryNormalizer.titleNormalizer
  private val start      = LocalDateTime.of(2026, 10, 5, 18, 0)

  private def lalkaAt(cinema: models.Cinema): ProjectedListing = {
    val row = CinemaMovie(Movie("Lalka", releaseYear = Some(2026)), cinema, None, None, None, Nil, Nil, Seq(Showtime(start, None)))
    ProjectedListing.of(Listing.of(cinema, row, normalizer), row)
  }
  private def slotOf(read: ProjectedListing): models.Source = normalizer.slotKey(read.listing.cinema, read.listing.cleanTitle)
  private def decided(film: Int, read: ProjectedListing*) =
    ResolverDecision(read.map(_.listing.key), Some(TmdbId(film)), 0.9, ResolverDecision.Basis.OwnMatch, Nil)()
  /** The film `id` with `title`, holding a slot at each of `read`, TMDB film 7. */
  private def film(id: String, title: String, read: ProjectedListing*) =
    StoredMovieRecord(title, None, MovieRecord(tmdbId = Some(TmdbId(7)), data = read.map(l => slotOf(l) -> SourceData(title = Some("Lalka"),
      rawTitle = Some("Lalka"), releaseYear = Some(2026))).toMap), FilmId(id), Some(s"lalka$id|"))

  "an index" should "hold a listing and its slot while its venue publishes it, and neither once it leaves" in {
    val live = new LiveProjectionIndex(normalizer)
    val read = lalkaAt(Multikino)
    val slot = StoredFilmSlots.slotOf(read.listing, normalizer)
    live.listing(read.listing.key) shouldBe None
    live.publishedAt(slot) shouldBe false
    live.update(Seq(Multikino.displayName -> Seq(read)), Seq(read.listing.key), Seq(decided(1, read)), Nil, SpecYear)
    live.listing(read.listing.key) shouldBe Some(read.listing)
    live.publishedAt(slot) shouldBe true
    live.update(Seq(Multikino.displayName -> Nil), Nil, Nil, Nil, SpecYear)
    live.listing(read.listing.key) shouldBe None
    live.publishedAt(slot) shouldBe false
  }

  it should "name the take a replaced decision held before, and none for a listing it never replaced" in {
    val live = new LiveProjectionIndex(normalizer)
    val read = lalkaAt(Multikino)
    def update(film: Int) = live.update(Seq(Multikino.displayName -> Seq(read)), Seq(read.listing.key), Seq(decided(film, read)), Nil, SpecYear)
    update(1)
    live.priorTake(read.listing.key) shouldBe None
    update(2)
    live.priorTake(read.listing.key).map(_.basis) shouldBe Some(ResolverDecision.Basis.OwnMatch)
  }

  it should "move a stored film's listings only when its content or its slots' picks moved" in {
    val live  = new LiveProjectionIndex(normalizer)
    val read  = lalkaAt(Multikino)
    def update(stored: StoredMovieRecord) = live.update(Seq(Multikino.displayName -> Seq(read)), Seq(read.listing.key), Seq(decided(7, read)), Seq(stored), SpecYear)
    update(film("f1", "Lalka", read))
    val same = update(film("f1", "Lalka", read))               // read again from the store: another object, the same content
    (same.films, same.listings) shouldBe ((Set.empty, Set.empty))
    val retitled = update(film("f1", "Lalka (retitled)", read))  // its own title moved, its slots' picks did not
    (retitled.films, retitled.listings) shouldBe ((Set(FilmId("f1")), Set.empty))
  }

  it should "re-point no listing of a stored film retitled with the same slots, and the listings of one whose slot's title moved" in {
    val live = new LiveProjectionIndex(normalizer)
    val read = lalkaAt(Multikino)
    def update(stored: StoredMovieRecord) = live.update(Seq(Multikino.displayName -> Seq(read)), Seq(read.listing.key), Seq(decided(7, read)), Seq(stored), SpecYear)
    update(film("f1", "Lalka", read))
    update(film("f1", "Lalka (retitled)", read))   // its own title moved, its slots as they were, each picked alike
    val retitled = live.reslotted.get
    val yearOf2025 = film("f1", "Lalka (retitled)", read)
    update(yearOf2025.copy(record = yearOf2025.record.copy(data = Map(slotOf(read) -> SourceData(title = Some("Lalka II"), rawTitle = Some("Lalka"), releaseYear = Some(2026))))))
    thePoint { (retitled, live.reslotted.get > 0) shouldBe ((0, true)) }
  }

  it should "leave a listing a write placed where it meant for the next projection, and move one it did not" in {
    val live   = new LiveProjectionIndex(normalizer)
    val read   = lalkaAt(Multikino)
    val stored = film("f1", "Lalka", read)
    live.update(Seq(Multikino.displayName -> Seq(read)), Seq(read.listing.key), Seq(decided(7, read)), Seq(stored), SpecYear)
    val key = stored.key(normalizer)
    live.written(Seq(ProjectedFilm(stored.id, 1, stored.title, stored.year, key, stored.record, Seq(read.listing.key))), Nil, SpecYear)
    live.update(Seq(Multikino.displayName -> Seq(read)), Seq(read.listing.key), Seq(decided(7, read)), Seq(stored), SpecYear).listings shouldBe empty
    live.written(Seq(ProjectedFilm(stored.id, 1, stored.title, stored.year, key, stored.record, Seq(read.listing.key))), Nil, SpecYear)
    live.written(Seq(ProjectedFilm(FilmId("f9"), 9, "Lalka", None, "lalka9|", stored.record, Seq(read.listing.key))), Nil, SpecYear)
    live.update(Seq(Multikino.displayName -> Seq(read)), Seq(read.listing.key), Seq(decided(7, read)), Seq(stored), SpecYear).listings should contain(read.listing.key)
  }

  /** The cluster of Lalka at Multikino and Helios, stored as `before` holds it (`Nil`: no film yet), then written onto one film of both: its change list. */
  private def clusterWritten(before: Seq[StoredMovieRecord]): Seq[TakeChange] = {
    val live    = new LiveProjectionIndex(normalizer)
    val (multikino, helios) = (lalkaAt(Multikino), lalkaAt(Helios))
    val keys    = Seq(multikino.listing.key, helios.listing.key)
    live.update(Seq(Multikino.displayName -> Seq(multikino), Helios.displayName -> Seq(helios)), keys, Seq(decided(7, multikino, helios)), before, SpecYear)
    val both    = film("f1", "Lalka", multikino, helios)
    live.written(Seq(ProjectedFilm(both.id, 1, both.title, both.year, both.key(normalizer), both.record, keys, touched = Option.when(before.nonEmpty)(Set(slotOf(helios))))), Nil, SpecYear)
  }

  it should "say a listing written onto a film joined a cluster when another listing of it was on one before" in {
    val changes = clusterWritten(Seq(film("f1", "Lalka", lalkaAt(Multikino))))
    changes.map(c => (c.listing, c.placing)) shouldBe Seq((lalkaAt(Helios).listing.key, TakeChange.Placing.JoinedPlaced))
  }

  it should "say a listing written onto a film started a cluster when no listing of it was on one before" in {
    clusterWritten(Nil).map(_.placing).toSet shouldBe Set(TakeChange.Placing.NewCluster)
  }

  it should "keep the facts before a re-publication of as many listings as it is bounded to" in {
    val live = new LiveProjectionIndex(normalizer)
    val keys = (0 to LiveProjectionIndex.FormerlyKept).map(n => ListingKey.Published(models.Rialto.displayName, s"Film $n", None, Nil))
    def read(runtime: Option[Int]) = keys.map(k => ProjectedListing(Listing(models.Rialto, k, k.rawTitle, k.rawTitle, k.rawTitle, None, Nil, runtime, None, None), 0, 1))
    val decisions = keys.map(k => ResolverDecision(Seq(k), Some(TmdbId(1)), 0.9, ResolverDecision.Basis.OwnMatch, Nil)())
    live.update(Seq(models.Rialto.displayName -> read(None)), keys, decisions, Nil, SpecYear)
    live.update(Seq(models.Rialto.displayName -> read(Some(100))), keys, decisions, Nil, SpecYear)
    keys.count(key => live.formerly(key).isEmpty) shouldBe 1   // the one republished first
  }

  it should "let a slot go once neither a listing is published at it nor a stored film is, and not before" in {
    val live   = new LiveProjectionIndex(normalizer)
    val read   = lalkaAt(Multikino)
    val stored = film("f1", "Lalka", read)
    def update(listings: Seq[ProjectedListing], films: Seq[StoredMovieRecord]) =
      live.update(Seq(Multikino.displayName -> listings), listings.map(_.listing.key), listings.map(l => decided(7, l)), films, SpecYear)
    update(Seq(read), Nil)
    live.slotsHeld shouldBe 1
    update(Nil, Nil)
    live.slotsHeld shouldBe 0                       // a listing alone, gone
    update(Seq(read), Seq(stored))
    update(Nil, Seq(stored))
    live.slotsHeld shouldBe 1                       // the film still has its slot
    update(Nil, Nil)
    live.slotsHeld shouldBe 0                       // a film alone, gone
    update(Seq(read), Seq(stored))
    update(Seq(read), Nil)
    thePoint {
      live.slotsHeld shouldBe 1                     // the listing still has its slot
    }
  }
}

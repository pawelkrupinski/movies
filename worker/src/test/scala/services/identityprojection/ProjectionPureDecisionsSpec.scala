package services.identityprojection

import models.{FilmId, ImdbId, ListingKey, MovieRecord, StoredMovieRecord, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.*
import services.identity.measures.{Listing, Resolution}
import ratchets.testsupport.ThePoint.thePoint

/** The pure decisions split out of the identity projection's mixed methods: each a value in, a value out, no store, clock or logger. */
class ProjectionPureDecisionsSpec extends AnyFlatSpec with Matchers {

  private val normalizer = services.movies.SingleCountryNormalizer.titleNormalizer

  private def film(id: String, record: MovieRecord = MovieRecord(), touched: Option[Set[models.Source]] = None) =
    ProjectedFilm(FilmId(id), 1L, id, Some(2020), s"$id|2020", record, Nil, touched)

  "the guard's verdict" should "hold a shrink back as the next in a row until the grace is spent, then write it" in {
    ProjectionProgress.Initial.copy(consecutiveShrinks = 0).held(Some("empties"), grace = 2) shouldBe Some(("empties", 1))
    ProjectionProgress.Initial.copy(consecutiveShrinks = 1).held(Some("empties"), grace = 2) shouldBe Some(("empties", 2))
    ProjectionProgress.Initial.copy(consecutiveShrinks = 2).held(Some("empties"), grace = 2) shouldBe None
    ProjectionProgress.Initial.copy(consecutiveShrinks = 1).held(None, grace = 2) shouldBe None
  }

  private val scopeOf = ProjectionScope(whole = false, Set(FilmId("a")), Set.empty, Set.empty)

  "a projection's progress" should "build on nothing after a begin, keep what a refusal asks to, and count scoped periodic ones" in {
    val written = ProjectionProgress.Initial.committed(ProjectionScope.Whole, IdentityProjection.Mode.Reconcile, counters = 7)
    written shouldBe ProjectionProgress.Initial.copy(ownTakes = ProjectionProgress.StoredTakes.Own, lastWrite = Some(ProjectionProgress.Last(7)))
    written.begun.lastWrite shouldBe None
    written.begun.refused(stored = ProjectionProgress.StoredFilms.AsLastLeft, previous = written).lastWrite shouldBe written.lastWrite
    written.begun.refused(stored = ProjectionProgress.StoredFilms.Unknown, previous = written).lastWrite shouldBe None
    (written.hasBuiltOn, written.begun.hasBuiltOn, written.buildsOn(7), written.buildsOn(8)) shouldBe ((true, false, true, false))
    val scoped = written.committed(scopeOf, IdentityProjection.Mode.Periodic, counters = 8)
    thePoint {
      scoped.scopedSinceWhole shouldBe 1
      scoped.committed(scopeOf, IdentityProjection.Mode.Changed, counters = 8).scopedSinceWhole shouldBe 1
      scoped.committed(ProjectionScope.Whole, IdentityProjection.Mode.Reconcile, counters = 8).scopedSinceWhole shouldBe 0
      ProjectionProgress.Initial.shrunk.shrunk.consecutiveShrinks shouldBe 2
      ProjectionProgress.Initial.shrunk.unshrunk.consecutiveShrinks shouldBe 0
      ProjectionProgress.Initial.asked.periodAsked shouldBe true
    }
  }

  "what a written projection goes on to do" should "follow its scope, its reconcile and what the store declined" in {
    val moved = Some(ProjectionScope(whole = false, Set(FilmId("a")), Set.empty, Set.empty))
    IdentityProjection.AfterWrite.of(ProjectionScope.Whole, IdentityProjection.Mode.Reconcile, IdentityProjectionMetrics.Reconciliation.Unmeasured, moved, declined = 0) shouldBe
      IdentityProjection.AfterWrite(handsSuspects = true, reconciled = IdentityProjectionMetrics.Reconciliation.Unmeasured, drift = None, commits = true)
    IdentityProjection.AfterWrite.of(scopeOf, IdentityProjection.Mode.Periodic, IdentityProjectionMetrics.Reconciliation.Measured, moved, declined = 2) shouldBe
      IdentityProjection.AfterWrite(handsSuspects = false, reconciled = IdentityProjectionMetrics.Reconciliation.Measured, drift = moved, commits = false)
    IdentityProjection.AfterWrite.of(ProjectionScope.Whole, IdentityProjection.Mode.Changed, IdentityProjectionMetrics.Reconciliation.NotReconciling, None, declined = 0) shouldBe
      IdentityProjection.AfterWrite(handsSuspects = false, reconciled = IdentityProjectionMetrics.Reconciliation.NotReconciling, drift = None, commits = true)
  }

  "a mode" should "read its listings where it is asked to, and reconcile as its kind says" in {
    (IdentityProjection.Mode.Changed.readsChanged, IdentityProjection.Mode.Periodic.readsChanged) shouldBe ((true, false))
    IdentityProjection.Mode.Periodic.reconciles(scopedSinceWhole = 11, between = 11) shouldBe true
    IdentityProjection.Mode.Periodic.reconciles(scopedSinceWhole = 10, between = 11) shouldBe false
  }

  "a scope" should "hold the stored films it names, or all of them when it is the whole corpus" in {
    val stored = Seq(StoredMovieRecord("A", Some(2020), MovieRecord(), FilmId("a")), StoredMovieRecord("B", Some(2020), MovieRecord(), FilmId("b")))
    IdentityProjection.storedIn(ProjectionScope.Whole, stored) shouldBe stored
    IdentityProjection.storedIn(ProjectionScope(whole = false, Set(FilmId("b")), Set.empty, Set.empty), stored) shouldBe stored.tail
  }

  "a scoped projection" should "reconcile only with a scope to measure against, and draft the whole corpus when it reconciles or has no scope" in {
    val scope  = ProjectionScope(whole = false, Set(FilmId("a")), Set.empty, Set.empty)
    val scoped = ProjectionScoping.Scoped(ProjectionScope.Changes.none, null, Some(ProjectionScope.Changes.none), Some(scope))
    scoped.reconciled shouldBe IdentityProjectionMetrics.Reconciliation.Measured
    scoped.copy(moved = None).reconciled shouldBe IdentityProjectionMetrics.Reconciliation.Unmeasured
    scoped.draftScope(IdentityProjectionMetrics.Reconciliation.NotReconciling) shouldBe scope
    scoped.draftScope(IdentityProjectionMetrics.Reconciliation.Unmeasured) shouldBe scope
    scoped.draftScope(IdentityProjectionMetrics.Reconciliation.Measured) shouldBe ProjectionScope.Whole
    scoped.copy(moved = None).draftScope(IdentityProjectionMetrics.Reconciliation.Unmeasured) shouldBe ProjectionScope.Whole
  }

  "the venue pages that moved" should "change the listings on them, all when the feed lost count, none when it held and nothing moved" in {
    def listing(page: String) = {
      val key = ListingKey.Native(models.KinoMuza.displayName, page, "Belle")
      ProjectedListing(Listing(models.KinoMuza, key, "Belle", "Belle", "Belle", None, Nil, None, None, None), 0, 1)
    }
    val (muza, rialto) = (models.KinoMuza, models.Rialto)
    val onMoved = listing("page-1").listing.key
    val venues  = Seq[(models.Cinema, Seq[ProjectedListing])](muza -> Seq(listing("page-1"), listing("page-2")))
    ProjectionScoping.pageChanges(Some(Seq(muza -> "page-1")), venues).listings shouldBe Set(onMoved)
    ProjectionScoping.pageChanges(Some(Seq(rialto -> "page-1")), venues).listings shouldBe empty
    ProjectionScoping.pageChanges(Some(Nil), venues) shouldBe ProjectionScope.Changes.none
    ProjectionScoping.pageChanges(None, venues).listings should have size 2
    // a listing no venue page backs (a published one) is no listing a page moved under
    val published = ProjectedListing(Listing(models.KinoMuza, ListingKey.Published(models.KinoMuza.displayName, "Belle", None, Nil), "Belle", "Belle", "Belle",
      None, Nil, None, None, None), 0, 1)
    ProjectionScoping.pageChanges(None, Seq[(models.Cinema, Seq[ProjectedListing])](muza -> Seq(published))).listings shouldBe empty
  }

  "the drafter's scope" should "widen only a scope short of the whole corpus, and say what its slot memo reused" in {
    val holder = StoredMovieRecord("f", Some(2020), MovieRecord(), FilmId("held"))
    val index  = ProjectionIndex(Map.empty, Map(FilmId("held") -> holder), Map.empty, Map.empty, FilmIdCounters.empty, Nil, Map.empty,
      Map.empty)(normalizer)
    val scoped = ProjectionScope(whole = false, Set.empty, Set.empty, Set.empty)
    ProjectionScope.widened(index, scoped, Seq("f|2020"), Set.empty, normalizer).map(_.films) shouldBe Some(Set("held"))
    ProjectionScope.widened(index, ProjectionScope.Whole, Seq("f|2020"), Set.empty, normalizer) shouldBe None
    ProjectionDrafter.slotNotes((3, 4), (1, 2, 3), ProjectionScope.Whole) shouldBe
      Seq("venue slots reused 3, built 4 (rows moved 1, priors moved 2, new 3)")
    ProjectionDrafter.slotNotes((3, 4), (1, 2, 3), ProjectionScope(whole = false, Set(FilmId("a"), FilmId("b")), Set.empty, Set(ListingKey.Published("V", "T", None, Nil)))) shouldBe
      Seq("venue slots reused 3, built 4 (rows moved 1, priors moved 2, new 3)", "scope 2 stored films, 0 clusters, 1 listings")
    ProjectionDrafter.slotNotes((3, 4), (1, 2, 3), ProjectionScope(whole = false, Set(FilmId("a")), Set.empty, Set.empty)).size shouldBe 2
  }

  "the write's comparison" should "write whole a lean film another writer moved, or any of a store without lean slots" in {
    val lean = film("f", touched = Some(Set.empty))
    ProjectionWrite.wholeWhereUnsafe(Seq(lean), Set.empty, ProjectionWrite.StoredSlots.Lean).head.touched shouldBe Some(Set.empty)
    ProjectionWrite.wholeWhereUnsafe(Seq(lean), Set(FilmId("f")), ProjectionWrite.StoredSlots.Lean).head.touched shouldBe None
    ProjectionWrite.wholeWhereUnsafe(Seq(lean), Set.empty, ProjectionWrite.StoredSlots.InRecord).head.touched shouldBe None
    ProjectionWrite.wholeWhereUnsafe(Seq(film("g")), Set(FilmId("g")), ProjectionWrite.StoredSlots.InRecord).head shouldBe film("g")
  }

  it should "see a film as moved when it is new, or its key or record differs, and patch only a scoped projection's kept key" in {
    val stored = StoredMovieRecord("f", Some(2020), MovieRecord(imdbId = Some(ImdbId("tt1"))), FilmId("f"))
    val before = Map(stored.id -> stored)
    val moved  = ProjectionWrite.movedFrom(before, normalizer)
    moved(film("new")) shouldBe true
    moved(film("f", MovieRecord(imdbId = Some(ImdbId("tt1"))))) shouldBe false
    moved(film("f", MovieRecord(imdbId = Some(ImdbId("tt2"))))) shouldBe true
    ProjectionWrite.patchSource(before, normalizer, ProjectionScope.Whole)(film("f")) shouldBe None
    ProjectionWrite.patchSource(before, normalizer, scopeOf)(film("f")) shouldBe Some(stored.record)
    ProjectionWrite.patchSource(before, normalizer, scopeOf)(film("f").copy(key = "other|2020")) shouldBe None
  }

  it should "announce a film whose TMDB answer is whole and which was identified otherwise" in {
    val tmdb   = MovieRecord(tmdbId = Some(TmdbId(1))).copy(data = Map(models.Tmdb -> models.SourceData()))
    val before = Map(FilmId("f") -> StoredMovieRecord("f", Some(2020), MovieRecord(tmdbId = Some(TmdbId(2))), FilmId("f")))
    ProjectionWrite.identified(Seq(film("f", tmdb), film("new", tmdb)), before).map(_.id.value) shouldBe Seq("f", "new")
    ProjectionWrite.identified(Seq(film("f", MovieRecord(tmdbId = Some(TmdbId(2))))), before) shouldBe empty
    ProjectionWrite.identified(Seq(film("f", MovieRecord(tmdbId = Some(TmdbId(1))))), before) shouldBe empty // details still to come
  }

  "the parked film" should "lose its TMDB id and take a key and a place of its own" in {
    val parked = ProjectedFilmWrites.parkedAs(film("f", MovieRecord(tmdbId = Some(TmdbId(5))), touched = Some(Set.empty)))
    (parked.key, parked.record.tmdbId, parked.touched) shouldBe (("~f|", None, None))
  }

  "the recorded fingerprints" should "move by what was added and what was dropped, and not at all when none was" in {
    RecordedSlotFingerprints.moved(Set(1L, 2L), Set(2L, 3L)) shouldBe Some((Set(3L), Set(1L)))
    RecordedSlotFingerprints.moved(Set(1L), Set(1L)) shouldBe None
  }

  "a resolve's outcome" should "be refused for a crossing or a model not ready, ready with a resolution, and rethrow any other failure" in {
    import IdentityProjection.Answered
    import IdentityProjectionMetrics.Refusal
    import scala.util.{Failure, Success}
    val crossing = new IdentityResolver.FamilyCrossing(2, "two families")
    IdentityProjection.answered(Failure(crossing)) shouldBe Answered.Refused(Refusal.Crossing, "two families")
    IdentityProjection.answered(Success(None)) shouldBe Answered.Refused(Refusal.NotReady, "the identity model is not ready")
    val resolved = IdentityProjection.Resolved(Resolution(Nil, 0, Map.empty, Nil, Nil, 0, 0, 0, 0, 0, Map.empty), Nil)
    IdentityProjection.answered(Success(Some(resolved))) shouldBe Answered.Ready(resolved)
    val other = new IllegalStateException("boom")
    thePoint {
      intercept[IllegalStateException](IdentityProjection.answered(Failure(other))) shouldBe other
    }
  }
}

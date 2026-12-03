package services.identityprojection

import models.{FilmId, ListingKey, MovieRecord, StoredMovieRecord}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.*
import services.identity.measures.Listing

/** The pure decisions split out of the identity projection's mixed methods: each a value in, a value out, no store, clock or logger. */
class ProjectionPureDecisionsSpec extends AnyFlatSpec with Matchers {

  private val normalizer = services.movies.SingleCountryNormalizer.titleNormalizer

  private def film(id: String, record: MovieRecord = MovieRecord(), touched: Option[Set[models.Source]] = None) =
    ProjectedFilm(FilmId(id), 1L, id, Some(2020), s"$id|2020", record, Nil, touched)

  "the guard's verdict" should "hold a shrink back as the next in a row until the grace is spent, then write it warned" in {
    ShrinkVerdict.of(Some("empties"), held = 0, grace = 2) shouldBe ShrinkVerdict.Hold("empties", 1)
    ShrinkVerdict.of(Some("empties"), held = 1, grace = 2) shouldBe ShrinkVerdict.Hold("empties", 2)
    ShrinkVerdict.of(Some("empties"), held = 2, grace = 2) shouldBe ShrinkVerdict.Write(Some("empties"))
    ShrinkVerdict.of(None, held = 1, grace = 2) shouldBe ShrinkVerdict.Write(None)
  }

  "a projection's progress" should "build on nothing after a begin, keep what a refusal asks to, and count scoped periodic ones" in {
    val written = ProjectionProgress().committed(whole = true, periodic = true, counters = 7)
    written shouldBe ProjectionProgress(ownTakes = true, last = Some(ProjectionProgress.Last(7)))
    written.begun.last shouldBe None
    written.begun.refused(keep = true, previous = written).last shouldBe written.last
    written.begun.refused(keep = false, previous = written).last shouldBe None
    (written.hasBuiltOn, written.begun.hasBuiltOn, written.buildsOn(7), written.buildsOn(8)) shouldBe ((true, false, true, false))
    val scoped = written.committed(whole = false, periodic = true, counters = 8)
    scoped.scopedSinceWhole shouldBe 1
    scoped.committed(whole = false, periodic = false, counters = 8).scopedSinceWhole shouldBe 1
    scoped.committed(whole = true, periodic = true, counters = 8).scopedSinceWhole shouldBe 0
    ProjectionProgress().shrunk.shrunk.consecutiveShrinks shouldBe 2
    ProjectionProgress().shrunk.unshrunk.consecutiveShrinks shouldBe 0
    ProjectionProgress().asked.periodAsked shouldBe true
  }

  "what a written projection goes on to do" should "follow its scope, its reconcile and what the store declined" in {
    AfterWrite.of(whole = true, periodic = true, reconciling = true, reconcile = false, declined = 0) shouldBe
      AfterWrite(handsSuspects = true, reconciled = Some(false), checksDrift = false, commits = true)
    AfterWrite.of(whole = false, periodic = true, reconciling = true, reconcile = true, declined = 2) shouldBe
      AfterWrite(handsSuspects = false, reconciled = Some(true), checksDrift = true, commits = false)
    AfterWrite.of(whole = true, periodic = false, reconciling = false, reconcile = false, declined = 0) shouldBe
      AfterWrite(handsSuspects = false, reconciled = None, checksDrift = false, commits = true)
  }

  it should "do what it decided in order: suspects, reconcile, drift, the take reports, and the commit last" in {
    val done = scala.collection.mutable.ListBuffer.empty[String]
    AfterWrite.of(whole = true, periodic = true, reconciling = true, reconcile = true, declined = 0).run(
      done += "suspects", measured => done += s"reconciled $measured", done += "drift", done += "told", done += "commit")
    done.toList shouldBe List("suspects", "reconciled true", "drift", "told", "commit")
    done.clear()
    AfterWrite.of(whole = false, periodic = false, reconciling = false, reconcile = false, declined = 1).run(
      done += "suspects", measured => done += s"reconciled $measured", done += "drift", done += "told", done += "commit")
    done.toList shouldBe List("told")
  }

  "the progress's guard" should "dispatch a held shrink with its number and a written one with its warning" in {
    ProjectionProgress(consecutiveShrinks = 1).guarded(Some("empties"), grace = 2)((why, n) => s"held $why $n", w => s"written $w") shouldBe "held empties 2"
    ProjectionProgress(consecutiveShrinks = 2).guarded(Some("empties"), grace = 2)((why, n) => s"held $why $n", w => s"written $w") shouldBe "written Some(empties)"
  }

  "a mode" should "read its listings where it is asked to, and reconcile as its kind says" in {
    IdentityProjection.Mode.Changed.listingsFrom(() => "changed", () => "whole")() shouldBe "changed"
    IdentityProjection.Mode.Periodic.listingsFrom(() => "changed", () => "whole")() shouldBe "whole"
    IdentityProjection.Mode.Periodic.reconciles(scopedSinceWhole = 11, between = 11) shouldBe true
    IdentityProjection.Mode.Periodic.reconciles(scopedSinceWhole = 10, between = 11) shouldBe false
  }

  "a scope" should "hold the stored films it names, or all of them when it is the whole corpus" in {
    val stored = Seq(StoredMovieRecord("A", Some(2020), MovieRecord(), FilmId("a")), StoredMovieRecord("B", Some(2020), MovieRecord(), FilmId("b")))
    IdentityProjection.storedIn(ProjectionScope.Whole, stored) shouldBe stored
    IdentityProjection.storedIn(ProjectionScope(whole = false, Set("b"), Set.empty, Set.empty), stored) shouldBe stored.tail
  }

  "a scoped projection" should "reconcile only with a scope to measure against, and draft the whole corpus when it reconciles or has no scope" in {
    val scope  = ProjectionScope(whole = false, Set("a"), Set.empty, Set.empty)
    val scoped = ProjectionScoping.Scoped(ProjectionScope.Changes.none, null, Some(ProjectionScope.Changes.none), Some(scope))
    scoped.reconciles(reconciling = true) shouldBe true
    scoped.reconciles(reconciling = false) shouldBe false
    scoped.copy(moved = None).reconciles(reconciling = true) shouldBe false
    scoped.draftScope(reconcile = false) shouldBe scope
    scoped.draftScope(reconcile = true) shouldBe ProjectionScope.Whole
    scoped.copy(moved = None).draftScope(reconcile = false) shouldBe ProjectionScope.Whole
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
  }

  "the drafter's scope" should "widen only a scope short of the whole corpus, and say what its slot memo reused" in {
    ProjectionDrafter.slotNotes((3, 4), (1, 2, 3), ProjectionScope.Whole) shouldBe
      Seq("venue slots reused 3, built 4 (rows moved 1, priors moved 2, new 3)")
    ProjectionDrafter.slotNotes((3, 4), (1, 2, 3), ProjectionScope(whole = false, Set("a"), Set.empty, Set.empty)).size shouldBe 2
  }

  "the write's comparison" should "write whole a lean film another writer moved, or any of a store without lean slots" in {
    val lean = film("f", touched = Some(Set.empty))
    ProjectionWrite.wholeWhereUnsafe(Seq(lean), Set.empty, holdsSlotsLean = true).head.touched shouldBe Some(Set.empty)
    ProjectionWrite.wholeWhereUnsafe(Seq(lean), Set("f"), holdsSlotsLean = true).head.touched shouldBe None
    ProjectionWrite.wholeWhereUnsafe(Seq(lean), Set.empty, holdsSlotsLean = false).head.touched shouldBe None
    ProjectionWrite.wholeWhereUnsafe(Seq(film("g")), Set("g"), holdsSlotsLean = false).head shouldBe film("g")
  }

  it should "number the plan's counters only when it adds some" in {
    val plan = ProjectionPlan(Nil, Nil, Seq(FilmIdCounter("f|2020", 3L)), Regroupings(0, 0, 0, 0, 0))
    ProjectionWrite.numbered(plan) shouldBe Some(plan.counterAdditions)
    ProjectionWrite.numbered(plan.copy(counterAdditions = Nil)) shouldBe None
  }

  it should "see a film as moved when it is new, or its key or record differs, and patch only a scoped projection's kept key" in {
    val stored = StoredMovieRecord("f", Some(2020), MovieRecord(imdbId = Some("tt1")), FilmId("f"))
    val before = Map(stored.id -> stored)
    val moved  = ProjectionWrite.movedFrom(before, normalizer)
    moved(film("new")) shouldBe true
    moved(film("f", MovieRecord(imdbId = Some("tt1")))) shouldBe false
    moved(film("f", MovieRecord(imdbId = Some("tt2")))) shouldBe true
    ProjectionWrite.patchSource(before, normalizer, patch = false)(film("f")) shouldBe None
    ProjectionWrite.patchSource(before, normalizer, patch = true)(film("f")) shouldBe Some(stored.record)
    ProjectionWrite.patchSource(before, normalizer, patch = true)(film("f").copy(key = "other|2020")) shouldBe None
  }

  it should "announce a film whose TMDB answer is whole and which was identified otherwise" in {
    val tmdb   = MovieRecord(tmdbId = Some(1)).copy(data = Map(models.Tmdb -> models.SourceData()))
    val before = Map(FilmId("f") -> StoredMovieRecord("f", Some(2020), MovieRecord(tmdbId = Some(2)), FilmId("f")))
    ProjectionWrite.identified(Seq(film("f", tmdb), film("new", tmdb)), before).map(_.id.value) shouldBe Seq("f", "new")
    ProjectionWrite.identified(Seq(film("f", MovieRecord(tmdbId = Some(2)))), before) shouldBe empty
    ProjectionWrite.identified(Seq(film("f", MovieRecord(tmdbId = Some(1)))), before) shouldBe empty // details still to come
  }

  "the parked film" should "lose its TMDB id and take a key and a place of its own" in {
    val parked = ProjectedFilmWrites.parkedAs(film("f", MovieRecord(tmdbId = Some(5)), touched = Some(Set.empty)))
    (parked.key, parked.record.tmdbId, parked.touched) shouldBe (("~f|", None, None))
  }

  "the recorded fingerprints" should "move by what was added and what was dropped, and not at all when none was" in {
    RecordedSlotFingerprints.moved(Set(1L, 2L), Set(2L, 3L)) shouldBe Some((Set(3L), Set(1L)))
    RecordedSlotFingerprints.moved(Set(1L), Set(1L)) shouldBe None
  }

  "a suspect count" should "be made unless it is over the same decisions and listings as the last" in {
    SuspectTakeCount.fresh(None, (1, 2)) shouldBe true
    SuspectTakeCount.fresh(Some((1, 2)), (1, 2)) shouldBe false
    SuspectTakeCount.fresh(Some((1, 2)), (1, 3)) shouldBe true
  }
}

package services.movies

import java.time.Instant

import models.{CacheKey, CinemaShowing, FilmId, KinoEtiuda, MovieRecord, SourceData, StoredMovieRecord}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.{AbsentReason, ReadFailure, ReadOutcome}
import tools.ThePoint.thePoint

/** The pure decisions the corpus mirror's hydrate and change-stream applies and the retired-venue sweep make, over
 *  values, no store and no cache: what each returns for the shapes it must tell apart. */
class WorkerSmallDecisionsSpec extends AnyFlatSpec with Matchers {

  // --- CorpusHydrate ---

  "CorpusHydrate.readAgain" should "read again only an empty answer with attempts left" in {
    thePoint {
      CorpusHydrate.readAgain(rows = 0, attempt = 0, maxAttempts = 1) shouldBe true
      CorpusHydrate.readAgain(rows = 0, attempt = 1, maxAttempts = 1) shouldBe false
      CorpusHydrate.readAgain(rows = 5, attempt = 0, maxAttempts = 3) shouldBe false
      CorpusHydrate.readAgain(rows = 0, attempt = 0, maxAttempts = 0) shouldBe false
    }
  }

  "CorpusHydrate.bootEnd" should "call a non-empty read whole and an empty one given up" in {
    thePoint {
      CorpusHydrate.bootEnd(3) shouldBe BootReadEnd.Whole
      CorpusHydrate.bootEnd(0) shouldBe BootReadEnd.GaveUp
    }
  }

  private val film = FilmId("1")
  private val record = MovieRecord(data = Map(CinemaShowing(KinoEtiuda, "a") -> SourceData(title = Some("A"))))
  private def stored(id: String) = StoredMovieRecord("A", Some(2025), record, FilmId(id))

  "CollidedDocuments.unionOf" should "be unreadable when any document failed" in {
    val failed = ReadOutcome.Failed(ReadFailure.Thrown(new RuntimeException("boom")))
    thePoint {
      CollidedDocuments.unionOf(Seq(ReadOutcome.Answered(stored("1")), failed)).shouldBe(None)
    }
  }

  it should "leave nothing to union when every document was deleted since the scan" in {
    val gone = ReadOutcome.Absent(AbsentReason.EmptyAnswer("film"))
    thePoint {
      CollidedDocuments.unionOf(Seq(gone, gone)) shouldBe Some(None)
    }
  }

  it should "union the documents that answered, a deleted one aside" in {
    val gone = ReadOutcome.Absent(AbsentReason.EmptyAnswer("film"))
    thePoint {
      CollidedDocuments.unionOf(Seq(ReadOutcome.Answered(stored("1")), gone)).flatten.map(_.data.keySet).shouldBe(Some(record.data.keySet))
    }
  }

  // --- CorpusStreamApplies ---

  "CorpusStreamApplies.upsertChange" should "store a copy and announce it when the resident row differs" in {
    val held   = MovieRecord()
    val cached = record
    thePoint {
      CorpusStreamApplies.upsertChange(Some(held), cached, Some(film), film) shouldBe
        CorpusStreamApplies.UpsertChange(store = true, announce = true)
    }
  }

  it should "store and announce a film the cache does not hold" in {
    thePoint {
      CorpusStreamApplies.upsertChange(None, record, None, film) shouldBe
        CorpusStreamApplies.UpsertChange(store = true, announce = true)
    }
  }

  it should "leave the echo of the cache's own write as the very object, and announce nothing" in {
    thePoint {
      CorpusStreamApplies.upsertChange(Some(record), record, Some(film), film) shouldBe
        CorpusStreamApplies.UpsertChange(store = false, announce = false)
    }
  }

  it should "still store the very object when the index does not hold its id under the key" in {
    thePoint {
      CorpusStreamApplies.upsertChange(Some(record), record, None, film) shouldBe
        CorpusStreamApplies.UpsertChange(store = true, announce = false)
    }
  }

  private val residentKey = CacheKey("film", None, identity)

  "CorpusStreamApplies.venueSlotsPlan" should "decline a film that is not resident" in {
    val venues = VenueSlots(FilmId("1"), Map.empty)
    thePoint {
      CorpusStreamApplies.venueSlotsPlan(None, venues) shouldBe
        CorpusStreamApplies.VenueSlotsPlan.Declined(ChangeStreamMetrics.VenueDecline.CacheNotResident)
    }
  }

  it should "decline a venue whose slots differ from the resident ones" in {
    val venues = VenueSlots(FilmId("1"), Map(KinoEtiuda -> Seq(CinemaShowing(KinoEtiuda, "b") -> SourceData())))
    thePoint {
      CorpusStreamApplies.venueSlotsPlan(Some(residentKey -> record), venues) shouldBe
        CorpusStreamApplies.VenueSlotsPlan.Declined(ChangeStreamMetrics.VenueDecline.CacheSlotsDiffer)
    }
  }

  it should "store over the resident row, under its key, venues holding its slots" in {
    val venues = VenueSlots(FilmId("1"), Map(KinoEtiuda -> Seq(CinemaShowing(KinoEtiuda, "a") -> SourceData())))
    thePoint {
      CorpusStreamApplies.venueSlotsPlan(Some(residentKey -> record), venues) shouldBe
        CorpusStreamApplies.VenueSlotsPlan.Store(residentKey, record)
    }
  }

  // --- RetiredVenueRows.plan ---

  private val T0     = Instant.parse("2026-09-20T12:00:00Z")
  private val cutoff = T0.plusSeconds(3600)
  private def id(venue: String, film: String) = SlotKeyed.idOf(FilmId(film), s"$venue␟title")
  private val roster = Set("Live A", "Live B", "Live C", "Live D", "Live E", "Live F")

  "RetiredVenueRows.plan" should "delete a retired venue's rows older than the cutoff, from both stores" in {
    val stamps = Map(id("Gone", "f1") -> T0, id("Live A", "f1") -> T0, id("Live B", "f1") -> T0, id("Live C", "f1") -> T0,
                     id("Live D", "f1") -> T0, id("Live E", "f1") -> T0, id("Live F", "f1") -> T0,
                     id("Live A", "f2") -> T0, id("Live B", "f2") -> T0, id("Live C", "f2") -> T0)
    thePoint {
      RetiredVenueRows.plan(Some(stamps), Some(stamps), roster, cutoff) shouldBe
        RetiredVenueRows.Plan.Delete(Set(id("Gone", "f1")), Set(id("Gone", "f1")))
    }
  }

  it should "spare a row whose freshest twin was written after the cutoff" in {
    val fresh = T0.plusSeconds(7200)
    val live  = roster.toSeq.map(v => id(v, "f1") -> T0).toMap
    val screenings = live + (id("Gone", "f1") -> T0)
    val slots      = live + (id("Gone", "f1") -> fresh)
    thePoint {
      RetiredVenueRows.plan(Some(screenings), Some(slots), roster, cutoff) shouldBe RetiredVenueRows.Plan.Delete(Set.empty, Set.empty)
    }
  }

  it should "do nothing when no venue is retired" in {
    val stamps = roster.toSeq.map(v => id(v, "f1") -> T0).toMap
    thePoint {
      RetiredVenueRows.plan(Some(stamps), Some(stamps), roster, cutoff) shouldBe RetiredVenueRows.Plan.Nothing
    }
  }

  it should "refuse a roster that retires more than the share the stores may lose" in {
    val stamps = Map(id("Gone 1", "f1") -> T0, id("Live A", "f1") -> T0)
    thePoint {
      RetiredVenueRows.plan(Some(stamps), Some(stamps), roster, cutoff) shouldBe RetiredVenueRows.Plan.Refused(Set("Gone 1"), 2)
    }
  }

  it should "refuse an empty roster, and a sweep one of whose stores could not be read" in {
    val stamps = Map(id("Gone", "f1") -> T0)
    thePoint {
      RetiredVenueRows.plan(Some(stamps), Some(stamps), Set.empty, cutoff) shouldBe RetiredVenueRows.Plan.EmptyRoster
      RetiredVenueRows.plan(Some(stamps), None, roster, cutoff) shouldBe RetiredVenueRows.Plan.Unreadable
      RetiredVenueRows.plan(None, Some(stamps), roster, cutoff) shouldBe RetiredVenueRows.Plan.Unreadable
    }
  }
}

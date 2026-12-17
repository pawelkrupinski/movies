package services.movies

import models.FilmId

import models.{Cinema, CinemaShowing, Showtime, Source, SourceData, ShowtimesDigest}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.LocalDateTime
import tools.ThePoint.thePoint

/**
 * The `movie_slots` split: per-cinema `SourceData` stored one row per
 * `(filmId, slotKey)` instead of embedded in the film document. Covers the storage
 * contract [[InMemorySlotsRepository]] and [[MongoSlotsRepository]] both owe, plus
 * the pure helpers the write/read paths are built from.
 *
 * The round-trip case is the load-bearing one: a slot has to come back addressed by
 * the SAME `Source` it went in as, or a re-scrape lands on a different slot and the
 * film grows a duplicate.
 */
class SlotsRepositorySpec extends AnyFlatSpec with Matchers {

  private val cinema: Cinema = Cinema.all.head
  private val slotA: Source  = cinema
  private val slotB: Source  = CinemaShowing(cinema, "dubbing")

  private def sd(title: String, poster: Option[String] = None) =
    SourceData(title = Some(title), posterUrl = poster)

  private def repo = new InMemorySlotsRepository()

  "slotsOf" should "key each slot by its wire form" in {
    thePoint {
      SlotsRepository.slotsOf(Map(slotA -> sd("A"), slotB -> sd("B"))).keySet shouldBe
        Set(slotA.displayName, slotB.displayName)
    }
  }

  it should "drop showtimes — they stay authoritative in screenings" in {
    val withTimes = sd("A").copy(showtimes = Seq(Showtime(LocalDateTime.of(2026, 7, 27, 20, 0), None)))
    thePoint {
      SlotsRepository.slotsOf(Map(slotA -> withTimes))(slotA.displayName).showtimes shouldBe empty
    }
  }

  "stitch" should "round-trip a slot back to the same Source it was stored under" in {
    val data = Map(slotB -> sd("B"))
    thePoint {
      SlotsRepository.stitch(SlotsRepository.slotsOf(data)) shouldBe data
    }
  }

  it should "drop a wire key that no longer names a known Source" in {
    thePoint {
      SlotsRepository.stitch(Map("no-such-cinema-anywhere" -> sd("X"))) shouldBe empty
    }
  }

  it should "re-apply the superseded-cinema-slot rule, so a bare slot can't resurrect" in {
    // A bare-cinema slot alongside a per-title slot for the SAME cinema is superseded —
    // exactly as the movies codec drops it on decode.
    val stitched = SlotsRepository.stitch(
      Map(slotA.displayName -> sd("bare"), slotB.displayName -> sd("dub")))
    thePoint {
      stitched.keySet shouldBe Set(slotB)
    }
  }

  "slotOps" should "emit nothing when the slots are unchanged" in {
    val data = Map(slotA -> sd("A"))
    thePoint {
      SlotsRepository.slotOps(data, data) shouldBe empty
    }
  }

  it should "upsert a changed slot and delete a removed one" in {
    val before = Map(slotA -> sd("A"), slotB -> sd("B"))
    val after  = Map(slotA -> sd("A2"))
    val ops    = SlotsRepository.slotOps(before, after)
    thePoint {
      ops(slotA.displayName).map(_.title) shouldBe Some(Some("A2"))
      ops(slotB.displayName)              shouldBe None
    }
  }

  it should "ignore a showtimes-only change — those are the screenings collection's job" in {
    val before = Map(slotA -> sd("A").copy(showtimes = Seq(Showtime(LocalDateTime.of(2026, 7, 27, 18, 0), None))))
    val after  = Map(slotA -> sd("A").copy(showtimes = Seq(Showtime(LocalDateTime.of(2026, 7, 27, 20, 0), None))))
    thePoint {
      SlotsRepository.slotOps(before, after) shouldBe empty
    }
  }

  "the repository" should "store, read back and replace a film's slots" in {
    val r = repo
    r.replaceFilm(FilmId("f1"), Map("a" -> sd("A"), "b" -> sd("B")), _root_.tools.SpecClock.PinnedInstant)
    r.findForFilm(FilmId("f1")).keySet shouldBe Set("a", "b")
    r.replaceFilm(FilmId("f1"), Map("a" -> sd("A")), _root_.tools.SpecClock.PinnedInstant)
    thePoint {
      r.findForFilm(FilmId("f1")).keySet shouldBe Set("a")      // "b" pruned as stale
    }
  }

  it should "clear every slot when replaced with an empty map" in {
    val r = repo
    r.replaceFilm(FilmId("f1"), Map("a" -> sd("A")), _root_.tools.SpecClock.PinnedInstant)
    r.replaceFilm(FilmId("f1"), Map.empty, _root_.tools.SpecClock.PinnedInstant)
    thePoint {
      r.findForFilm(FilmId("f1")) shouldBe empty
    }
  }

  it should "upsert and delete one slot without touching the others" in {
    val r = repo
    r.replaceFilm(FilmId("f1"), Map("a" -> sd("A"), "b" -> sd("B")), _root_.tools.SpecClock.PinnedInstant)
    r.upsertSlot(FilmId("f1"), "a", sd("A2"), _root_.tools.SpecClock.PinnedInstant)
    r.findForFilm(FilmId("f1"))("a").title shouldBe Some("A2")
    r.deleteSlot(FilmId("f1"), "b")
    thePoint {
      r.findForFilm(FilmId("f1")).keySet shouldBe Set("a")
    }
  }

  it should "keep films apart in findAll and drop only the deleted one" in {
    val r = repo
    r.replaceFilm(FilmId("f1"), Map("a" -> sd("A")), _root_.tools.SpecClock.PinnedInstant)
    r.replaceFilm(FilmId("f2"), Map("a" -> sd("Z")), _root_.tools.SpecClock.PinnedInstant)
    r.findAll().keySet shouldBe Set(FilmId("f1"), FilmId("f2"))
    r.deleteFilm(FilmId("f1"))
    thePoint {
      r.findAll().keySet shouldBe Set(FilmId("f2"))
    }
  }

  // The read rule for the transitional state where a film has BOTH an embedded map and
  // stored rows, and the two disagree. Prod PL 2026-07-27: 81 of the 82 films holding
  // both had diverging key sets, 14 of them with a cinema the stored rows did not carry
  // — those 14 were being served with fewer cinemas than the corpus held.
  "merge" should "keep a cinema the embedded map has and the stored rows do not" in {
    // Two DISTINCT cinemas, so neither supersedes the other and the union is visible.
    val other: Source = Cinema.all(1)
    val merged = SlotsRepository.merge(Map(slotA -> sd("embedded-only")), Map(other.displayName -> sd("B")))
    thePoint {
      merged.keySet shouldBe Set(slotA, other)
      merged(slotA).title shouldBe Some("embedded-only")
    }
  }

  it should "let a stored row win a key both carry — it is the fresher write path" in {
    thePoint {
      SlotsRepository.merge(Map(slotA -> sd("stale")), Map(slotA.displayName -> sd("fresh")))(slotA).title shouldBe
        Some("fresh")
    }
  }

  it should "collapse to exactly the stored rows once the embedded copy is retired" in {
    thePoint {
      SlotsRepository.merge(Map.empty, Map(slotA.displayName -> sd("A"))) shouldBe
        SlotsRepository.stitch(Map(slotA.displayName -> sd("A")))
    }
  }

  it should "leave an un-migrated film's embedded map alone, showtimes included" in {
    val withTimes = sd("A").copy(showtimes = Seq(Showtime(LocalDateTime.of(2026, 7, 27, 20, 0), None)))
    thePoint {
      SlotsRepository.merge(Map(slotA -> withTimes), Map.empty) shouldBe Map(slotA -> withTimes)
    }
  }

  it should "still drop a bare-cinema slot superseded by a per-title one across the union" in {
    // embedded carries the legacy bare-Cinema key, stored carries the per-title one that
    // supersedes it — the union must not resurrect the twin `stitch` exists to drop.
    thePoint {
      SlotsRepository.merge(Map(slotA -> sd("bare")), Map(slotB.displayName -> sd("per-title"))).keySet shouldBe
        Set(slotB)
    }
  }

  // THE CONTRACT `watch` OWES, in the same words as the screenings twin's: a genuine change
  // rings, a no-op write does not. The ring is what carries a slot that lands after the
  // film's last projection to the read model (prod, 2026-09-07 — nothing watched this
  // collection); the no-op guard is what keeps a wide release's unchanged rows from buying
  // a re-projection each.
  "watch" should "ring on a genuine change, NOT on an identical rewrite, and stop after close" in {
    val r     = repo
    val rings = new java.util.concurrent.atomic.AtomicInteger(0)
    val last  = new java.util.concurrent.atomic.AtomicReference[FilmId](FilmId(""))
    val handle = r.watchApplied((filmId, applied) => { rings.incrementAndGet(); last.set(filmId); applied() }).get

    r.upsertSlot(FilmId("f1"), "a", sd("A"), _root_.tools.SpecClock.PinnedInstant)
    rings.get() shouldBe 1
    last.get()  shouldBe FilmId("f1")

    r.upsertSlot(FilmId("f1"), "a", sd("A"), _root_.tools.SpecClock.PinnedInstant)              // identical → no-op, must not ring
    rings.get() shouldBe 1

    r.upsertSlot(FilmId("f1"), "a", sd("A", Some("p")), _root_.tools.SpecClock.PinnedInstant)   // changed → rings
    rings.get() shouldBe 2

    r.replaceFilm(FilmId("f1"), Map("a" -> sd("A", Some("p"))), _root_.tools.SpecClock.PinnedInstant) // the whole film, unchanged → no ring
    rings.get() shouldBe 2

    r.deleteSlot(FilmId("f1"), "absent")                  // nothing to delete → no ring
    rings.get() shouldBe 2

    r.deleteFilm(FilmId("f1"))                            // the film goes → rings
    rings.get() shouldBe 3

    handle.close()
    r.upsertSlot(FilmId("f1"), "b", sd("B"), _root_.tools.SpecClock.PinnedInstant)              // unsubscribed → no more rings
    thePoint {
      rings.get() shouldBe 3
    }
  }

  // The per-film read's failure signal. An in-memory read cannot fail, so this pins the
  // contract's shape; MovieRepositoryIntegrationSpec pins the Mongo side's `false`.
  "findForFilmChecked" should "report a genuinely slot-less film as a COMPLETE empty read" in {
    thePoint {
      repo.findForFilmChecked(FilmId("nobody")) shouldBe tools.ReadOutcome.Answered(Map.empty)
    }
  }

  "the composite id" should "survive a filmId that itself contains the separator" in {
    val weird = s"film${SlotKeyed.IdSep}odd"
    thePoint {
      SlotKeyed.filmIdOf(SlotKeyed.idOf(FilmId(weird), "slot")) shouldBe FilmId("film")   // documents the known limit
      SlotKeyed.idOf(FilmId("f1"), "a") shouldBe SideRowId(s"f1${SlotKeyed.IdSep}a")
    }
  }

  it should "split back into the film id and slot key it was built from" in {
    val id = SlotKeyed.idOf(FilmId("film|2026"), s"Kino Muza\u241fDune")
    thePoint {
      (SlotKeyed.filmIdOf(id), SlotKeyed.slotKeyOf(id)) shouldBe (FilmId("film|2026"), s"Kino Muza\u241fDune")
    }
  }

  // A partial update's `before` is the cache's record, whose slots may come from the `movies`
  // document's embedded copy alone — no `movie_slots` row behind them. When that venue then gains
  // showtimes the slot itself is unchanged, so it used to write the showtimes row with no slot row
  // beside it: the venue read declined that film from then on (venue_read_failed, prod 2026-10-02).
  "slotOps" should "write a slot whose showtimes appear, even when the slot itself is unchanged" in {
    val slot   = sd("A")
    val listed = slot.copy(showtimes = Seq(Showtime(LocalDateTime.of(2026, 10, 3, 20, 0), None)))
    thePoint {
      SlotsRepository.slotOps(Map(slotA -> slot), Map(slotA -> listed)) shouldBe Map(slotA.displayName -> Some(slot))
      SlotsRepository.slotOps(Map.empty, Map(slotA -> listed)) shouldBe Map(slotA.displayName -> Some(slot))
    }
  }

  // The cache keeps every slot stripped: its showtimes gone, their digest and starts kept. Read as "no showtimes", every
  // projection patch of a venue whose showtimes moved rewrote its unchanged slot row — a `movie_slots` event, which sends
  // the read model's change apply down the whole-film path: most of every country's whole-film re-reads (2026-10-04).
  it should "not write a slot whose stripped copy held showtimes already, when only its showtimes move" in {
    val at     = (h: Int) => Seq(Showtime(LocalDateTime.of(2026, 10, 3, h, 0), None))
    val cached = ShowtimesDigest.stripSlot(sd("A").copy(showtimes = at(18)))
    thePoint {
      SlotsRepository.slotOps(Map(slotA -> cached), Map(slotA -> sd("A").copy(showtimes = at(20)))) shouldBe empty
    }
  }
}

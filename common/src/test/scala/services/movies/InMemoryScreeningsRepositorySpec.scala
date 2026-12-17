package services.movies

import models.FilmId

import models.{KinoMuranow, Kinoteka, Showtime, SourceData, Tmdb, ListingKey}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.time.LocalDateTime
import java.util.concurrent.atomic.AtomicInteger
import tools.ThePoint.thePoint

class InMemoryScreeningsRepositorySpec extends AnyFlatSpec with Matchers {

  private def st(h: Int) = Showtime(LocalDateTime.of(2026, 6, 8, h, 0), Some(s"https://book/$h"))
  private def row(showtimes: Showtime*) = ListedShowtimes(showtimes, None)

  /** One film's screenings in slots A and B. */
  private def filmInTwoSlots(): InMemoryScreeningsRepository = {
    val repo = new InMemoryScreeningsRepository()
    repo.upsertSlot(FilmId("f|2026"), "A␟f", row(st(10)), _root_.tools.SpecClock.PinnedInstant)
    repo.upsertSlot(FilmId("f|2026"), "B␟f", row(st(11)), _root_.tools.SpecClock.PinnedInstant)
    repo
  }

  "upsertSlot" should "add a slot's showtimes, grouped per film and slot key" in {
    val repo = new InMemoryScreeningsRepository()
    repo.upsertSlot(FilmId("wonka|2026"), "Kino Muranów␟wonka", row(st(18), st(20)), _root_.tools.SpecClock.PinnedInstant)
    repo.upsertSlot(FilmId("wonka|2026"), "Kinoteka␟wonka",     row(st(19)), _root_.tools.SpecClock.PinnedInstant)
    thePoint {
      repo.findForFilm(FilmId("wonka|2026")) shouldBe Map(
        "Kino Muranów␟wonka" -> Seq(st(18), st(20)),
        "Kinoteka␟wonka"     -> Seq(st(19)))
      repo.findForFilm(FilmId("absent|2026")) shouldBe empty
      repo.findAll().keySet shouldBe Set(FilmId("wonka|2026"))
    }
  }

  // THE RULE THE WHOLE-FILM WRITE RESTS ON. `replaceFilm` is film-wide but its callers'
  // change is one venue: a venue re-scrapes, its own slot moves, the film's map therefore
  // differs, and every OTHER row of the film was rewritten with nothing but a new
  // `updatedAt`. Each of those rewrites rings the screenings change stream and buys the
  // read-model projector a stitch read plus a full projection of the same film — 297 of
  // 298 rows redundant on prod DE (2026-09-04), and the widest US film carries 3,327.
  "changedRows" should "name only the rows whose value moved, or that are not stored yet" in {
    val stored = Map("A␟f" -> row(st(10)), "B␟f" -> row(st(11)))
    thePoint {
      SlotKeyed.changedRows(stored, read = FilmRowsRead.Seen,
        Map("A␟f" -> row(st(10)), "B␟f" -> row(st(11)))) shouldBe empty          // nothing moved
      SlotKeyed.changedRows(stored, read = FilmRowsRead.Seen,
        Map("A␟f" -> row(st(10)), "B␟f" -> row(st(12)))) shouldBe
          Map("B␟f" -> row(st(12)))                                              // one venue moved
      SlotKeyed.changedRows(stored, read = FilmRowsRead.Seen,
        Map("A␟f" -> row(st(10)), "C␟f" -> row(st(13)))) shouldBe
          Map("C␟f" -> row(st(13)))                                              // a new venue is a change
      // Order matters inside a slot: two showtimes swapped is a different listing, not a
      // no-op, and `Seq` equality is what says so.
      SlotKeyed.changedRows(Map("A␟f" -> row(st(10), st(11))), read = FilmRowsRead.Seen,
        Map("A␟f" -> row(st(11), st(10)))) shouldBe Map("A␟f" -> row(st(11), st(10)))
    }
  }

  it should "name a row whose listing key moved though its showtimes did not" in {
    // A page-less venue correcting its own year gives its listing a new key (docs/design/
    // identity-resolver.md §4). The showtimes stay; the stored key must still follow.
    val listing = ListingKey.Published("Kino Muranów", "Belle", Some(2013), Nil)
    val stored  = Map("A␟f" -> ListedShowtimes(Seq(st(10)), Some(listing)))
    val moved   = Map("A␟f" -> ListedShowtimes(Seq(st(10)), Some(listing.copy(year = Some(2021)))))
    thePoint {
      SlotKeyed.changedRows(stored, read = FilmRowsRead.Seen, moved) shouldBe moved
      // …and a legacy row, stored before the key existed, takes it on its next write.
      SlotKeyed.changedRows(Map("A␟f" -> row(st(10))), read = FilmRowsRead.Seen, stored) shouldBe stored
    }
  }

  it should "write EVERYTHING when the read that would have compared them failed" in {
    // A read that did not see the film cannot say which rows are unchanged. Writing a row
    // that did not need it is the harmless direction; skipping one that did is not.
    thePoint {
      SlotKeyed.changedRows(Map.empty, read = FilmRowsRead.Unseen,
        Map("A␟f" -> row(st(10)))) shouldBe Map("A␟f" -> row(st(10)))
    }
  }

  it should "hold for the sibling collection's payload too, since both share the rule" in {
    // `movie_slots` rewrote every row of a film for one venue's change exactly as `screenings`
    // did — same shape, bigger documents. It is the same predicate, so it is proved once.
    val slot = SourceData(title = Some("Wonka"))
    thePoint {
      SlotKeyed.changedRows(Map("A␟f" -> slot), read = FilmRowsRead.Seen, Map("A␟f" -> slot)) shouldBe empty
      SlotKeyed.changedRows(Map("A␟f" -> slot), read = FilmRowsRead.Seen,
        Map("A␟f" -> slot.copy(title = Some("Wonka 2")))) shouldBe Map("A␟f" -> slot.copy(title = Some("Wonka 2")))
    }
  }

  "replaceFilm" should "set a film's screenings to exactly the given slots (deleting the rest)" in {
    val repo = filmInTwoSlots()
    repo.replaceFilm(FilmId("f|2026"), Map("B␟f" -> row(st(12))), _root_.tools.SpecClock.PinnedInstant) // A dropped, B updated
    repo.findForFilm(FilmId("f|2026")) shouldBe Map("B␟f" -> Seq(st(12)))
    repo.replaceFilm(FilmId("f|2026"), Map.empty, _root_.tools.SpecClock.PinnedInstant)                // empties → film gone
    thePoint {
      repo.findForFilm(FilmId("f|2026")) shouldBe empty
      repo.findAll() shouldBe empty
    }
  }

  "deleteSlot / deleteFilm" should "remove one slot or the whole film" in {
    val repo = filmInTwoSlots()
    repo.deleteSlot(FilmId("f|2026"), "A␟f")
    repo.findForFilm(FilmId("f|2026")) shouldBe Map("B␟f" -> Seq(st(11)))
    repo.deleteFilm(FilmId("f|2026"))
    thePoint {
      repo.findForFilm(FilmId("f|2026")) shouldBe empty
    }
  }

  "watch" should "ring on a genuine change, NOT on a no-op write, and stop after close" in {
    val repo  = new InMemoryScreeningsRepository()
    val rings = new AtomicInteger(0)
    val lastFilm = new java.util.concurrent.atomic.AtomicReference[FilmId](FilmId(""))
    val handle = repo.watchApplied((filmId, applied) => { rings.incrementAndGet(); lastFilm.set(filmId); applied() }).get

    repo.upsertSlot(FilmId("f|2026"), "A␟f", row(st(10)), _root_.tools.SpecClock.PinnedInstant)
    rings.get()    shouldBe 1
    lastFilm.get() shouldBe FilmId("f|2026")

    repo.upsertSlot(FilmId("f|2026"), "A␟f", row(st(10)), _root_.tools.SpecClock.PinnedInstant) // identical → no-op, must not ring
    rings.get() shouldBe 1

    repo.upsertSlot(FilmId("f|2026"), "A␟f", row(st(10), st(12)), _root_.tools.SpecClock.PinnedInstant) // changed → rings
    rings.get() shouldBe 2

    repo.deleteSlot(FilmId("f|2026"), "absent") // nothing to delete → no ring
    rings.get() shouldBe 2

    handle.close()
    repo.upsertSlot(FilmId("f|2026"), "B␟f", row(st(13)), _root_.tools.SpecClock.PinnedInstant) // unsubscribed → no more rings
    thePoint {
      rings.get() shouldBe 2
    }
  }

  // ── pure split helpers (the write-routing logic) ────────────────────────────
  "showtimesOf" should "keep only cinema slots that carry showtimes, keyed by wire-key" in {
    val data = Map[models.Source, SourceData](
      KinoMuranow -> SourceData(title = Some("Wonka"), showtimes = Seq(st(18), st(20))),
      Kinoteka    -> SourceData(title = Some("Wonka")),                              // no showtimes → excluded
      Tmdb        -> SourceData(title = Some("Wonka"), showtimes = Seq.empty))       // Tmdb never has showtimes
    thePoint {
      ScreeningsSplit.showtimesOf(data) shouldBe Map("Kino Muranów" -> Seq(st(18), st(20)))
    }
  }

  "screeningsOf" should "stamp each row with the listing key of the slot it came from" in {
    val slot = SourceData(title = Some("Wonka"), rawTitle = Some("Wonka (2D dubbing)"), releaseYear = Some(2023),
                          filmUrl = Some("https://muranow.pl/wonka"), showtimes = Seq(st(18)))
    val data = Map[models.Source, SourceData](
      models.CinemaShowing(KinoMuranow, "wonka") -> slot,
      Kinoteka                                   -> SourceData(title = Some("Wonka")))
    thePoint {
      ScreeningsSplit.screeningsOf(data) shouldBe Map("Kino Muranów␟wonka" -> ListedShowtimes(Seq(st(18)),
        Some(ListingKey.Native("Kino Muranów", "https://muranow.pl/wonka", "Wonka (2D dubbing)"))))
    }
  }

  "slotOps" should "emit an upsert only for a slot whose showtimes changed, a delete when they empty, and nothing for a metadata-only change" in {
    val before = Map[models.Source, SourceData](
      KinoMuranow -> SourceData(director = Seq("X"), showtimes = Seq(st(18))),
      Kinoteka    -> SourceData(showtimes = Seq(st(19))))
    val after = Map[models.Source, SourceData](
      KinoMuranow -> SourceData(director = Seq("Y"), showtimes = Seq(st(18))),       // metadata-only → no op
      Kinoteka    -> SourceData(showtimes = Seq.empty))                              // emptied → delete
    ScreeningsSplit.slotOps(before, after) shouldBe Map("Kinoteka" -> None)

    // a genuine showtime change → upsert
    val after2 = before + (KinoMuranow -> SourceData(showtimes = Seq(st(18), st(21))))
    thePoint {
      ScreeningsSplit.slotOps(before, after2) shouldBe
        Map("Kino Muranów" -> Some(ListedShowtimes(Seq(st(18), st(21)), Some(ListingKey.Published("Kino Muranów", "", None, Nil)))))

      // a slot removed entirely → delete
      ScreeningsSplit.slotOps(before, Map(KinoMuranow -> before(KinoMuranow))) shouldBe Map("Kinoteka" -> None)
    }
  }

  // The delete half of `MongoScreeningsRepository.replaceFilm`. It replaced a
  // `findForFilm` read + one `deleteOne` per stale slot with a single `deleteMany`, so
  // this predicate is now the ONLY thing deciding which screenings a whole-record write
  // destroys. The empty-`keep` case is the dangerous one: `replaceFilm(film, Map.empty)`
  // must still clear exactly that film (and nothing else) the way the old loop did.
  "staleSlotsFilter" should "scope to the one film and match every slot the write no longer names" in {
    def clauses(filmId: String, keep: Set[String]) =
      SlotKeyed.staleSlotsFilter(FilmId(filmId), keep)
        .toBsonDocument(classOf[org.bson.BsonDocument], com.mongodb.MongoClientSettings.getDefaultCodecRegistry)
        .getArray("$and")

    val kept = clauses("f|2026", Set("Bf"))
    kept.get(0).asDocument.getString("filmId").getValue shouldBe "f|2026" // never leaves the film
    val ninKept = kept.get(1).asDocument.getDocument("slotKey").getArray("$nin")
    ninKept.size                       shouldBe 1
    ninKept.get(0).asString.getValue   shouldBe "Bf" // the surviving slot is spared

    // No slots kept ⇒ `$nin: []`. Nothing is a member of the empty set, so this matches
    // EVERY slot of the film — an empty `slots` map clears it, precisely as before. A
    // filter that instead degenerated to "match nothing" (or dropped the filmId clause
    // and matched everything) is what this pins down.
    val none = clauses("f|2026", Set.empty)
    thePoint {
      none.get(0).asDocument.getString("filmId").getValue shouldBe "f|2026"
      none.get(1).asDocument.getDocument("slotKey").getArray("$nin").size shouldBe 0
    }
  }

  "stripShowtimes" should "empty every slot's showtimes, leaving the rest intact" in {
    val data = Map[models.Source, SourceData](
      KinoMuranow -> SourceData(title = Some("W"), director = Seq("D"), showtimes = Seq(st(18))),
      Tmdb        -> SourceData(title = Some("W")))
    val stripped = ScreeningsSplit.stripShowtimes(data)
    thePoint {
      stripped(KinoMuranow).showtimes shouldBe empty
      stripped(KinoMuranow).director  shouldBe Seq("D") // metadata preserved
      stripped(Tmdb)                  shouldBe data(Tmdb) // untouched (no showtimes)
    }
  }

  "stitch" should "take showtimes from screenings authoritatively, dropping any embedded copy without a doc" in {
    val data = Map[models.Source, SourceData](
      KinoMuranow -> SourceData(director = Seq("D"), showtimes = Seq.empty),          // stripped on disk
      Kinoteka    -> SourceData(showtimes = Seq(st(9))))                              // stray embedded, no screenings doc
    val screenings = Map("Kino Muranów" -> Seq(st(18), st(20)))                       // only Muranów in screenings
    val stitched = ScreeningsSplit.stitch(data, screenings)
    thePoint {
      stitched(KinoMuranow).showtimes shouldBe Seq(st(18), st(20)) // from screenings
      stitched(KinoMuranow).director  shouldBe Seq("D")            // metadata kept
      stitched(Kinoteka).showtimes    shouldBe empty               // no screenings doc → dropped (authoritative)

      // no screenings at all → every slot's showtimes dropped
      ScreeningsSplit.stitch(data, Map.empty)(Kinoteka).showtimes shouldBe empty
    }
  }
}

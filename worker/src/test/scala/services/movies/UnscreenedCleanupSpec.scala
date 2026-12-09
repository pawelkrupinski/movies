package services.movies

import models.StoredMovieRecord

import tools.SpecClock.given

import services.movies.SingleCountryNormalizer.titleNormalizer

import models.{Helios, MovieRecord, Showtime, Source, SourceData}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

/**
 * `UnscreenedCleanup` drops rows whose `cinemaShowings` map is empty — i.e.
 * the film stopped showing at every cinema since the last scrape tick's
 * prune step removed each cinema's slot. Reverses the older "keep forever"
 * policy: re-screenings will pay the cost of a fresh TMDB resolution rather
 * than the DB carrying dead enrichment data indefinitely.
 *
 * The in-memory view alone is NOT sufficient evidence of that, which is what
 * the corroboration specs below pin: on 2026-07-27 a pass fired 20s after a
 * restart, read an empty `cinemaData` off a cache that had not finished
 * hydrating, and deleted 19 still-playing arthouse features — each of whose
 * `movie_slots` rows the cascade then cleared, logging `slots=3` on the way
 * out.
 *
 * The corroborating witness is the durable RECORD (`MovieRepository.findByIdChecked`),
 * not `movie_slots` alone. Mid-migration a film's cinemas live in EITHER store, and
 * asking only the slot store convicts every film that has not been rewritten since
 * the split landed — its cinemas are in the `movies` document's embedded `sourceData`,
 * a collection it was never written to. A FAILED read is not evidence of emptiness
 * either.
 */
class UnscreenedCleanupSpec extends AnyFlatSpec with Matchers {

  // A REAL cinema slot names the film — that is what a scrape writes, and the row's
  // very KEY is derived from it. The bare `SourceData()` this used to be is a HUSK, and
  // the guard now tells the two apart, so a fake that could not express the difference
  // could not test it. Takes the title so each row keeps the identity its test expects.
  private def cinemaSlot(title: String) = SourceData(title = Some(title))
  /** A slot that kept its key and lost everything in it — no title, no showtimes. */
  private val huskSlot   = SourceData()
  /** A husk that is nonetheless still SHOWING: showtimes, no title. Prod holds one
   *  (`najswietszeserce|2025`), and it must survive. */
  private val untitledButShowing =
    SourceData(showtimes = Seq(Showtime(_root_.tools.SpecClock.PinnedDay.plusDays(1).atTime(12, 0), bookingUrl = None)))

  private def mkRecord(imdbId: String, cinemas: Map[models.Cinema, SourceData]): MovieRecord =
    MovieRecord(
      imdbId = Some(imdbId),
      data   = cinemas.map { case (c, sd) => (c: Source) -> sd }
    )

  /** The `_id` the cleanup's delete would cascade against — the same formula
   *  `MovieCache.invalidate` → `MovieRepository.delete` keys the row by. */
  private def filmId(title: String, year: Option[Int]): String =
    StoredMovieRecord.keyFor(title, year, titleNormalizer)

  /** Production's storage shape: showtimes in `screenings`, per-cinema slots in
   *  `movie_slots`. The corroborating read has to stitch both back, so a fake wired
   *  without them cannot express what the guard is actually deciding. */
  private def splitRepository(seed: Seq[(String, Option[Int], MovieRecord)] = Seq.empty) = {
    val slots = new InMemorySlotsRepository()
    val repository = new InMemoryMovieRepository(seed,
      screenings = Some(new InMemoryScreeningsRepository()), slots = Some(slots), normalizer = titleNormalizer)
    (repository, slots)
  }

  "removeUnscreened" should "delete rows whose cinemaShowings map is empty" in {
    val withCinema    = mkRecord("tt1", Map(Helios -> cinemaSlot("With")))
    val withoutCinema = mkRecord("tt2", Map.empty)
    val (repository, _) = splitRepository(Seq(
      ("With",    Some(2026), withCinema),
      ("Without", Some(2025), withoutCinema)
    ))
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()

    val removed = new UnscreenedCleanup(cache, repository, scheduler = tools.DaemonExecutors.scheduler("unscreened-cleanup"), clock = tools.SpecClock.Pinned).removeUnscreened()

    removed                                              shouldBe 1
    cache.get(cache.keyOf("With",    Some(2026)))        should not be empty
    cache.get(cache.keyOf("Without", Some(2025)))        shouldBe None
    // The repository re-derives the display title on read (as Mongo does); these
    // title-less records collapse to their sanitized _id prefix ("without"),
    // which `displayTitle` re-cases to "Without". The cleanup deleting the
    // unscreened row is what this pins.
    repository.deletes                                         should contain (("Without", Some(2025)))
  }

  it should "be idempotent — no-op when every row has at least one cinema slot" in {
    val (repository, _) = splitRepository(Seq(
      ("Drama",   Some(2026), mkRecord("tt1", Map(Helios -> cinemaSlot("Drama")))),
      ("Erupcja", Some(2026), mkRecord("tt2", Map(Helios -> cinemaSlot("Erupcja"))))
    ))
    val cache   = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val cleanup = new UnscreenedCleanup(cache, repository, scheduler = tools.DaemonExecutors.scheduler("unscreened-cleanup"), clock = tools.SpecClock.Pinned)

    cleanup.removeUnscreened()                 shouldBe 0
    cleanup.removeUnscreened()                 shouldBe 0  // second pass: still no-op
    repository.deletes                               shouldBe empty
  }

  /** The husk. Prod holds 146 rows whose every cinema slot lost its title, and the old
   *  "a cinema-keyed slot exists" test never nominated one of them — so they sat there
   *  serving an id-derived display title, and 92 of them kept `EnrichmentReaper` busy
   *  refreshing ratings for a film nobody screens. */
  it should "delete a row whose cinema slot kept its key but lost its title and showtimes" in {
    val husk = mkRecord("tt9", Map(Helios -> huskSlot))
    val (repository, _) = splitRepository(Seq(("Husk", Some(2025), husk)))
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    ProjectedRows.write(cache, cache.keyOf("Husk", Some(2025)), husk)

    new UnscreenedCleanup(cache, repository, scheduler = tools.DaemonExecutors.scheduler("unscreened-cleanup"), clock = tools.SpecClock.Pinned).removeUnscreened() shouldBe 1
    cache.get(cache.keyOf("Husk", Some(2025))) shouldBe empty
  }

  /** …but a slot can lose its title and still be SHOWING the film, and that row is alive.
   *  Convicting on the missing title alone would delete a film playing tonight — the exact
   *  failure this class exists to prevent, just reached from a new direction. */
  it should "KEEP an untitled slot that still carries showtimes" in {
    val showing = mkRecord("tt10", Map(Helios -> untitledButShowing))
    val (repository, _) = splitRepository(Seq(("Showing", Some(2025), showing)))
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    ProjectedRows.write(cache, cache.keyOf("Showing", Some(2025)), showing)

    new UnscreenedCleanup(cache, repository, scheduler = tools.DaemonExecutors.scheduler("unscreened-cleanup"), clock = tools.SpecClock.Pinned).removeUnscreened() shouldBe 0
    cache.get(cache.keyOf("Showing", Some(2025))) should not be empty
  }

  it should "count rows correctly when called on an empty cache" in {
    val (repository, _) = splitRepository()
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    new UnscreenedCleanup(cache, repository, scheduler = tools.DaemonExecutors.scheduler("unscreened-cleanup"), clock = tools.SpecClock.Pinned).removeUnscreened() shouldBe 0
  }

  it should "KEEP a MIGRATED row whose cinemas the durable store still holds in movie_slots" in {
    // The 2026-07-27 shape: the cache's view is empty (a pass that ran before hydration
    // finished), but the film's slots are sitting in `movie_slots` — so it is still
    // screening and must survive. The slot lands AFTER the cache hydrates, which is what
    // makes the two views disagree.
    val (repository, slots) = splitRepository(Seq(("Filipinana", Some(2026), mkRecord("tt9", Map.empty))))
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    slots.upsertSlot(filmId("Filipinana", Some(2026)), Helios.displayName, cinemaSlot("Filipinana"), _root_.tools.SpecClock.PinnedInstant)

    val removed = new UnscreenedCleanup(cache, repository, scheduler = tools.DaemonExecutors.scheduler("unscreened-cleanup"), clock = tools.SpecClock.Pinned).removeUnscreened()

    removed                                                    shouldBe 0
    cache.get(cache.keyOf("Filipinana", Some(2026)))     should not be empty
    repository.deletes                                         shouldBe empty
  }

  it should "KEEP an UNMIGRATED row whose cinemas are still embedded in the movies document" in {
    // Same disagreement, other store. This film has not been rewritten since the slots
    // split landed, so `movie_slots` holds NOTHING for it and its cinemas are still in the
    // `movies` document's own `sourceData`. A witness that asks only the slot store gets
    // an honest, successful, EMPTY answer and convicts a film that is playing tonight —
    // the guard has to read the union, which is what every serving reader already reads.
    val (repository, _) = splitRepository(Seq(("Clarissa", Some(2026), mkRecord("tt8", Map.empty))))
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    repository.putEmbeddedOutOfBand("Clarissa", Some(2026), mkRecord("tt8", Map(Helios -> cinemaSlot("Clarissa"))))

    val removed = new UnscreenedCleanup(cache, repository, scheduler = tools.DaemonExecutors.scheduler("unscreened-cleanup"), clock = tools.SpecClock.Pinned).removeUnscreened()

    removed                                                  shouldBe 0
    cache.get(cache.keyOf("Clarissa", Some(2026)))     should not be empty
    repository.deletes                                       shouldBe empty
  }

  it should "KEEP a row when the durable read failed rather than came back empty" in {
    // A failed read is not data: it cannot distinguish "no cinemas" from
    // "Mongo did not answer", so it must never authorise a delete.
    // `findByIdChecked`/`findByKeyChecked` answer `readOk = false` — "I could not tell
    // you" — while the row is genuinely there and `findAll` still sees it.
    val repository = new UnreadableByIdMovieRepository(Seq(("Blogoslawieni", Some(2026), mkRecord("tt7", Map.empty))), titleNormalizer = titleNormalizer)
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()

    val removed = new UnscreenedCleanup(cache, repository, scheduler = tools.DaemonExecutors.scheduler("unscreened-cleanup"), clock = tools.SpecClock.Pinned).removeUnscreened()

    removed                                                      shouldBe 0
    cache.get(cache.keyOf("Blogoslawieni", Some(2026)))    should not be empty
    repository.deletes                                           shouldBe empty
  }

  it should "still delete a row both the cache AND a healthy durable read call empty" in {
    // Genuine expiry — the one case that legitimately removes a row.
    val (repository, _) = splitRepository(Seq(("Dkfzakopeta", Some(2026), mkRecord("tt6", Map.empty))))
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()

    val removed = new UnscreenedCleanup(cache, repository, scheduler = tools.DaemonExecutors.scheduler("unscreened-cleanup"), clock = tools.SpecClock.Pinned).removeUnscreened()

    removed                                                     shouldBe 1
    cache.get(cache.keyOf("Dkfzakopeta", Some(2026)))     shouldBe None
  }

  // The cleanup judged a row, read the store, and THEN deleted it, under no lock: a scrape landing a
  // slot in between gave the film a cinema, and the delete still took it out of the cache and Mongo.
  it should "KEEP a row a scrape gave a cinema between the cleanup's check and its delete" in {
    lazy val cache: CaffeineMovieCache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    lazy val repository: InMemoryMovieRepository = new InMemoryMovieRepository(Seq(("Racing", Some(2026), mkRecord("tt8", Map.empty))),
        screenings = Some(new InMemoryScreeningsRepository()),
        slots = Some(new InMemorySlotsRepository()), normalizer = titleNormalizer) {
      private var landed = false
      override def findByKeyChecked(key: models.CacheKey)(using services.evidence.LatestTitleYear) = {
        val read = super.findByKeyChecked(key)
        if (!landed) { landed = true; cache.putSlotsIfPresent(key, Seq(Helios))((_, _) => cinemaSlot("Racing")) }
        read
      }
    }
    val key = cache.keyOf("Racing", Some(2026))

    new UnscreenedCleanup(cache, repository, scheduler = tools.DaemonExecutors.scheduler("unscreened-cleanup"), clock = tools.SpecClock.Pinned).removeUnscreened() shouldBe 0
    cache.get(key).map(_.cinemaData.keySet) shouldBe Some(Set(Helios))
    repository.deletes shouldBe empty
  }

  // The delete's outcome was ignored: a refused delete still evicted the row (back on the next
  // rehydrate) and counted it dropped.
  it should "keep, and not count, a row whose delete the store refused" in {
    val repository = new InMemoryMovieRepository(Seq(("Refused", Some(2026), mkRecord("tt9", Map.empty))), normalizer = titleNormalizer) {
      override def delete(film: models.FilmId): WriteOutcome = WriteOutcome.Declined("store unavailable")
    }
    val cache = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()

    new UnscreenedCleanup(cache, repository, scheduler = tools.DaemonExecutors.scheduler("unscreened-cleanup"), clock = tools.SpecClock.Pinned).removeUnscreened() shouldBe 0
    cache.get(cache.keyOf("Refused", Some(2026))) should not be empty
  }

  // ── Event-driven: the write that leaves a film with no cinema ─────────────────────────────

  /** Holds what the cleanup hands its scheduler — each drain of nominated rows, and anything it would delay — so a spec
   *  runs it by hand, and can say that nothing was put off. */
  private class HeldScheduler extends java.util.concurrent.ScheduledThreadPoolExecutor(1) {
    var executed = Vector.empty[Runnable]
    var delayed  = Vector.empty[Runnable]
    override def execute(command: Runnable): Unit = executed :+= command
    override def schedule(command: Runnable, delay: Long, unit: java.util.concurrent.TimeUnit): java.util.concurrent.ScheduledFuture[?] = {
      delayed :+= command
      super.schedule((() => ()): Runnable, 0, unit)
    }
    def runExecuted(): Unit = { val now = executed; executed = Vector.empty; now.foreach(_.run()) }
  }

  "start" should "drop a film on the write that leaves it with no cinema, with no pass over the cache" in {
    val (repository, _) = splitRepository(Seq(
      ("Ending",  Some(2026), mkRecord("tt1", Map(Helios -> cinemaSlot("Ending")))),
      ("Running", Some(2026), mkRecord("tt2", Map(Helios -> cinemaSlot("Running"))))))
    val cache     = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val scheduler = new HeldScheduler
    val cleanup   = new UnscreenedCleanup(cache, repository, scheduler, tools.SpecClock.Pinned)
    try {
      cleanup.start()
      val key = cache.keyOf("Ending", Some(2026))
      val id  = cache.idOf(key).get

      // The identity projection's write: the film's last venue stopped listing it.
      cache.writeProjected(id, key, mkRecord("tt1", Map.empty)) shouldBe WriteOutcome.Written
      scheduler.executed should have size 1
      scheduler.runExecuted()

      cache.get(key)                                       shouldBe None
      repository.deletes                                   shouldBe Seq(("Ending", Some(2026)))
      cache.get(cache.keyOf("Running", Some(2026)))        should not be empty
      scheduler.delayed                                    shouldBe empty
    } finally cleanup.stop()
  }

  it should "judge the films the cache held with no cinema before it subscribed, on subscribing" in {
    val (repository, _) = splitRepository(Seq(
      ("Stranded", Some(2026), mkRecord("tt5", Map.empty)),
      ("Running",  Some(2026), mkRecord("tt2", Map(Helios -> cinemaSlot("Running"))))))
    val cache     = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val scheduler = new HeldScheduler
    val cleanup   = new UnscreenedCleanup(cache, repository, scheduler, tools.SpecClock.Pinned)
    try {
      cleanup.start()
      scheduler.executed should have size 1
      scheduler.runExecuted()

      repository.deletes                            shouldBe Seq(("Stranded", Some(2026)))
      cache.get(cache.keyOf("Running", Some(2026))) should not be empty
      scheduler.delayed                             shouldBe empty
    } finally cleanup.stop()
  }

  it should "nominate nothing on a write that keeps a cinema, and spare a row a write gave a cinema back" in {
    val (repository, _) = splitRepository(Seq(("Back", Some(2026), mkRecord("tt3", Map(Helios -> cinemaSlot("Back"))))))
    val cache     = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val scheduler = new HeldScheduler
    val cleanup   = new UnscreenedCleanup(cache, repository, scheduler, tools.SpecClock.Pinned)
    try {
      cleanup.start()
      val key = cache.keyOf("Back", Some(2026))
      val id  = cache.idOf(key).get

      cache.writeProjected(id, key, mkRecord("tt3", Map(Helios -> cinemaSlot("Back"), models.Multikino -> cinemaSlot("Back"))))
      scheduler.executed shouldBe empty

      cache.writeProjected(id, key, mkRecord("tt3", Map.empty))
      cache.writeProjected(id, key, mkRecord("tt3", Map(Helios -> cinemaSlot("Back"))))   // before the drain ran
      scheduler.runExecuted()

      cache.get(key)     should not be empty
      repository.deletes shouldBe empty
    } finally cleanup.stop()
  }

  it should "KEEP a nominated row when the durable read failed" in {
    val repository = new UnreadableByIdMovieRepository(Seq(("Unread", Some(2026), mkRecord("tt4", Map(Helios -> cinemaSlot("Unread"))))),
      titleNormalizer = titleNormalizer)
    val cache     = new CaffeineMovieCache(repository, normalizer = titleNormalizer, clock = _root_.tools.SpecClock.Pinned).bootHydrated()
    val scheduler = new HeldScheduler
    val cleanup   = new UnscreenedCleanup(cache, repository, scheduler, tools.SpecClock.Pinned)
    try {
      cleanup.start()
      val key = cache.keyOf("Unread", Some(2026))
      cache.writeProjected(cache.idOf(key).get, key, mkRecord("tt4", Map.empty))
      scheduler.runExecuted()

      cache.get(key)     should not be empty
      repository.deletes shouldBe empty
    } finally cleanup.stop()
  }
}

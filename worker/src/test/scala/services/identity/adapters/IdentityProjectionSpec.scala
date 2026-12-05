package services.identity
package adapters

import models.CacheKey

import services.identityprojection.{IdentityProjection, IdentityProjectionMetrics, ProjectionTick, ProjectionWrite}
import tools.SpecTimeouts

import models.{Cinema, CinemaMovie, CinemaShowing, Helios, KinoApollo, KinoMuza, Movie, Multikino, Rialto, Showtime}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.{InMemoryMovieRepository, SingleCountryNormalizer}
import services.scrapes.InMemoryScrapeArchiveRepository

import java.time.{Clock, Instant, LocalDateTime, ZoneOffset}
import services.identity.vocabulary.Question
import services.identity.measures.{DecisionTrace, Listing, ResolverDecision}
import tools.SpecClock.given

/**
 * The identity projection wired over the real cache and an in-memory store: what a cut-over
 * country's worker writes, and that a second projection over the same listings writes nothing (P2).
 * The lookups know no film, so every cluster is concluded unmatched — the identity decisions
 * themselves are the resolver's and the plan's specs'.
 */
class IdentityProjectionSpec extends AnyFlatSpec with Matchers {

  private val normalizer = SingleCountryNormalizer.titleNormalizer
  private val clock      = Clock.fixed(Instant.parse("2026-09-26T10:00:00Z"), ZoneOffset.UTC)
  private val start      = LocalDateTime.of(2026, 9, 27, 18, 0)

  private def film(cinema: Cinema, title: String, year: Option[Int], hours: Int*): CinemaMovie =
    CinemaMovie(Movie(title, releaseYear = year), cinema, None, None, None, Nil, Nil, hours.map(h => Showtime(start.plusHours(h.toLong), None)))

  private val programme: Map[Cinema, Seq[CinemaMovie]] = Map(
    Multikino  -> Seq(film(Multikino, "Lalka", Some(2026), 0, 3), film(Multikino, "Obcy", Some(1979), 1)),
    Helios     -> Seq(film(Helios, "Lalka", Some(2026), 2), film(Helios, "Diuna", Some(2021), 5)),
    KinoApollo -> Seq(film(KinoApollo, "Lalka", Some(2026), 4)),
    Rialto     -> Seq(film(Rialto, "Obcy", Some(1979), 6)),
    KinoMuza   -> Seq(film(KinoMuza, "Diuna", Some(2021), 7, 8)))

  private def World(repository: services.movies.MovieRepository & services.movies.MovieChangeFeed = new InMemoryMovieRepository(normalizer = normalizer),
                    venues: Seq[Cinema] = programme.keys.toSeq, listingsRead: () => Unit = () => (),
                    announceFails: Boolean = false, whole: Boolean = false,
                    archive: InMemoryScrapeArchiveRepository = new InMemoryScrapeArchiveRepository,
                    accepted: InMemoryScrapeArchiveRepository = new InMemoryScrapeArchiveRepository,
                    filmIds: InMemoryFilmIdCounterStore = new InMemoryFilmIdCounterStore,
                    fingerprints: VenueSlotFingerprints = new InMemoryVenueSlotFingerprints,
                    resolveOverride: Option[Seq[Listing] => Option[IdentityProjection.Resolved]] = None,
                    backlog: () => Boolean = () => false): ProjectionWorld =
    new ProjectionWorld(repository, venues, clock, resolve = resolveOverride.fold(ProjectionWorld.unmatched)(resolve => read => resolve(read())),
      listingsRead = listingsRead, announceFails = announceFails, archive = archive, accepted = accepted, filmIds = filmIds,
      fingerprints = fingerprints, scopedBetweenWhole = if (whole) 0 else IdentityProjection.ScopedBetweenWhole, backlog = backlog)

  private val allShowtimes: Set[(String, LocalDateTime)] =
    programme.values.flatten.flatMap(cm => cm.showtimes.map(s => cm.cinema.displayName -> s.dateTime)).toSet

  "A cut-over country's first projection" should "store one film per title, every showtime on it, and announce each" in {
    val w = World()
    w.scrape(programme)
    val tick = w.projection.tick()
    tick.refused shouldBe None
    w.repository.findAll().map(_.title).sorted shouldBe Seq("Diuna", "Lalka", "Obcy")
    w.showtimes shouldBe allShowtimes
    w.repository.findAll().forall(_.record.readyToProject) shouldBe true
    w.cache.snapshot().map(_.id).toSet shouldBe w.repository.findAll().map(_.id).toSet
    w.announced.map(_.cleanTitle).sorted shouldBe Seq("Diuna", "Lalka", "Obcy")
    w.filmIds.allChecked().required.map(_.filmId).toSet shouldBe w.repository.findAll().map(_.id.value).toSet
  }

  "A projection's failures" should "be logged WITH their stacks, the announce naming its film, and a failed projection counted" in {
    val name   = classOf[IdentityProjection].getName
    val warned = (body: ProjectionWorld => Unit) => {
      val w = World(announceFails = true)
      w.scrape(programme)
      tools.LogCapture.thisThread(name)(body(w)).filter(_.getLevel == ch.qos.logback.classic.Level.WARN)
    }
    val announces = warned(_.projection.tick()).filter(_.getFormattedMessage.contains("announcing"))
    announces should have size 3
    announces.map(e => Option(e.getThrowableProxy).map(_.getMessage)).flatten.sorted shouldBe
      Seq("bus down for Diuna", "bus down for Lalka", "bus down for Obcy")

    val down   = World(listingsRead = () => throw new IllegalStateException("archive down"))
    val failed = tools.LogCapture.thisThread(name) { val _ = down.projection.projectQuietly() }.filter(_.getLevel == ch.qos.logback.classic.Level.WARN)
    failed.map(e => Option(e.getThrowableProxy).map(_.getMessage)) shouldBe Seq(Some("archive down"))
    down.refusals.toSeq shouldBe Seq(IdentityProjectionMetrics.Refusal.Failed) // and counted: the stored films keep serving
  }

  // The two refusals a resolve itself can call for: a model not ready yet (a boot before its first build) and a
  // constraint edge crossing families. Either leaves every stored film serving, writes nothing and is counted.
  it should "refuse, writing nothing, while the identity model is not ready or a constraint crosses families" in {
    val first = World()
    first.scrape(programme)
    first.projection.tick().refused shouldBe None
    val stored = first.repository.findAll().map(r => r.id -> r.record).toMap

    val notReady = World(first.repository, archive = first.archive, accepted = first.accepted, filmIds = first.filmIds,
      resolveOverride = Some(_ => None))
    notReady.scrape(programme - KinoMuza)
    val waiting = notReady.projection.tick()
    waiting.refused shouldBe Some("the identity model is not ready")
    waiting.written shouldBe 0
    waiting.atRest shouldBe false // wrote nothing, yet every film is still to project
    notReady.refusals.toSeq shouldBe Seq(IdentityProjectionMetrics.Refusal.NotReady)

    val crossing = World(first.repository, archive = first.archive, accepted = first.accepted, filmIds = first.filmIds,
      resolveOverride = Some(_ => throw new IdentityResolver.FamilyCrossing(2, "2 constraint edges cross a family")))
    crossing.scrape(programme - KinoMuza)
    crossing.projection.tick().refused shouldBe Some("2 constraint edges cross a family")
    crossing.refusals.toSeq shouldBe Seq(IdentityProjectionMetrics.Refusal.Crossing)

    first.repository.findAll().map(r => r.id -> r.record).toMap shouldBe stored // the stored films keep serving, untouched
  }

  // US run 563: the agreement reads 200 model takes against the evidence an apply; a projection writing nothing while
  // it still has takes to read is not the steady state, or the boot's settle stopped with 1,400 of them unread
  it should "not be at rest while the agreement left model takes unread, though it wrote nothing" in {
    var unread = true
    val w = World(backlog = () => unread)
    w.scrape(programme)
    w.projection.tick()
    val quiet = w.projection.tick(whole = true)
    quiet.wroteNothing shouldBe true
    quiet.atRest shouldBe false
    unread = false
    w.projection.tick(whole = true).atRest shouldBe true
  }

  // The venue slot fingerprints are a saving: a store that cannot take them must not fail the projection, and the
  // fingerprints it missed are written by the next one.
  it should "project through a fingerprint store that fails, and record the fingerprints once it answers again" in {
    var down = true
    val inner = new InMemoryVenueSlotFingerprints
    val flaky = new VenueSlotFingerprints {
      def all(): Set[Long] = inner.all()
      def update(add: Set[Long], remove: Set[Long]): Unit =
        if (down) throw new IllegalStateException("fingerprints down") else inner.update(add, remove)
    }
    val w = World(fingerprints = flaky)
    w.scrape(programme)
    w.projection.tick().refused shouldBe None
    w.repository.findAll().map(_.title).sorted shouldBe Seq("Diuna", "Lalka", "Obcy")
    inner.all() shouldBe empty

    down = false
    w.projection.tick().refused shouldBe None
    inner.all() should not be empty
  }

  // One at a time, a US boot's first projection waited on ~2,250 films' round-trips in a row.
  it should "write films nothing else holds or takes side by side" in {
    val inFlight = new java.util.concurrent.atomic.AtomicInteger
    val most     = new java.util.concurrent.atomic.AtomicInteger
    val slow = new InMemoryMovieRepository(normalizer = normalizer) {
      override def upsert(film: models.FilmId, key: CacheKey, e: models.MovieRecord): services.movies.WriteOutcome = {
        most.accumulateAndGet(inFlight.incrementAndGet(), math.max)
        try { Thread.sleep(50); super.upsert(film, key, e) } finally { inFlight.decrementAndGet(); () }
      }
    }
    val w = World(slow)
    w.scrape(programme)
    w.projection.tick().written shouldBe 3
    w.repository.findAll().map(_.title).sorted shouldBe Seq("Diuna", "Lalka", "Obcy")
    w.showtimes shouldBe allShowtimes
    most.get should be > 1
  }

  "The films a projection writes side by side" should "be only those no other film holds or takes" in {
    val w = World()
    w.scrape(programme)
    val first   = w.projection.tick().plan.get
    val stored  = w.repository.findAll()
    val renamed = first.films.map(f => if (f.title == "Obcy") f.copy(id = models.FilmId("new-obcy")) else f)
    // Every film already stored: none is new. A fresh id under a key a stored film holds is not free either.
    ProjectionWrite.independent(first.films, first.films, stored, normalizer) shouldBe empty
    ProjectionWrite.independent(renamed, renamed, stored, normalizer) shouldBe empty
    // New to an empty store, each under its own key: all of them — unless two of them take one key.
    ProjectionWrite.independent(first.films, first.films, Nil, normalizer) shouldBe first.films.map(_.id).toSet
    val twice = first.films :+ first.films.head.copy(id = models.FilmId("twin"))
    ProjectionWrite.independent(twice, twice, Nil, normalizer) shouldBe first.films.tail.map(_.id).toSet
  }

  "A projection" should "say how long each of its phases took and what it allocated" in {
    val w = World()
    w.scrape(programme)
    val phases = w.projection.tick().phases
    phases.map(_.name) shouldBe Seq("listings", "snapshot", "resolve", "agreement", "index", "seed", "draft", "details", "finish", "fingerprints",
      "guard", "compare", "writes")
    phases.foreach(p => (p.seconds >= 0 && p.allocatedBytes >= 0) shouldBe true)
    phases.map(_.allocatedBytes).sum should be > 0L
  }

  // The first projection builds every slot over no stored film, and from then on only what moves is rebuilt. The
  // slots it wrote are the next projection's prior slots, which a slot carries detail forward from: built over
  // them, each comes out as it was written, so they are no reason to build it again — a US tick rebuilt 300–500
  // slots a second time as "priors moved" for the ~200 whose rows had. These are projections of the whole corpus — a
  // boot's, an hourly reconciliation's: every film drafted, its slots memoised.
  "A projection of the whole corpus over unchanged listings" should "build no venue slot again, reusing the last projection's" in {
    val w = World(whole = true)
    w.scrape(programme)
    val first = w.projection.tick()
    first.slotsReused shouldBe 0
    first.slotsBuilt should be > 0
    val again = w.projection.tick()
    again.slotsBuilt shouldBe 0
    again.slotsReused shouldBe first.slotsBuilt
    again.wroteNothing shouldBe true
  }

  it should "hand the suspect-take count every listing a written projection of the whole corpus decided — a scoped one none" in {
    val w = World(whole = true)
    w.scrape(programme)
    val first = w.projection.tick()
    w.suspected.toSeq shouldBe Seq((first.resolution.get.decisions.size, first.listings))
    // handed again: whether the same decisions over the same listings are counted again is the count's to tell
    w.projection.tick(whole = true).scoped shouldBe false
    w.suspected.size shouldBe 2
    w.scrape(Map(KinoMuza -> Seq(film(KinoMuza, "Diuna", Some(2021), 7, 8, 9))))
    w.projection.tickChanged()
    w.suspected.size shouldBe 2
  }

  it should "hand the suspect-take count nothing the guard refused to write: the gauge says what is served" in {
    val w = World()
    w.scrape(programme)
    w.projection.tick()
    w.suspected.size shouldBe 1
    // Rialto and Multikino stop listing "Obcy": the guard refuses the whole projection for its grace
    w.scrape(Map(Rialto -> Seq(film(Rialto, "Diuna", Some(2021), 9)), Multikino -> programme(Multikino).take(1)))
    (1 to ProjectionGuard.Grace).foreach(_ => w.projection.tick(whole = true).refused should not be empty)
    w.suspected.size shouldBe 1
    w.projection.tick(whole = true).refused shouldBe None
    w.suspected.size shouldBe 2
  }

  it should "rebuild only the venue whose listing changed, and write that film with every showtime" in {
    val w = World(whole = true)
    w.scrape(programme)
    val first = w.projection.tick()
    // Another showtime, and a synopsis — a field the slot carries forward from its prior slot.
    val later = film(KinoMuza, "Diuna", Some(2021), 7, 8, 9).copy(synopsis = Some("Paul Atryda przybywa na Arrakis."))
    w.scrape(Map(KinoMuza -> Seq(later)))
    val tick = w.projection.tick()
    tick.slotsBuilt shouldBe 1
    tick.slotsReused shouldBe first.slotsBuilt - 1
    tick.slotMisses shouldBe ((1, 0, 0))   // the one venue's rows moved; no prior slot, no new listing
    tick.written shouldBe 1
    w.showtimes shouldBe allShowtimes + (KinoMuza.displayName -> start.plusHours(9))
    // What it wrote is now that venue's prior slot, synopsis and all: what the slot was built INTO, not a reason to
    // build it again.
    val next = w.projection.tick()
    next.slotsBuilt shouldBe 0
    next.wroteNothing shouldBe true
  }

  // A worker restarts on every deploy, and its memo with it: the first projection after a boot rebuilt every venue
  // slot of the country (a US boot: ~24 s, ~7.3 GB, against ~6 s, ~760 MB a steady tick).
  it should "build no venue slot again after a restart, when nothing moved while the worker was down" in {
    val w = World(whole = true)
    w.scrape(programme)
    val first = w.projection.tick()
    w.projection.tick().slotsBuilt shouldBe 0
    val booted = w.restarted
    val tick   = booted.projection.tick()
    tick.slotsBuilt shouldBe 0
    tick.slotsReused shouldBe first.slotsBuilt
    tick.wroteNothing shouldBe true
    booted.rowsRead shouldBe empty
    booted.showtimes shouldBe allShowtimes
    booted.projection.tick().slotsBuilt shouldBe 0
  }

  it should "rebuild after a restart only the venue whose listing changed while the worker was down" in {
    val w = World(whole = true)
    w.scrape(programme)
    val first = w.projection.tick()
    w.projection.tick()
    val booted = w.restarted
    booted.scrape(Map(KinoMuza -> Seq(film(KinoMuza, "Diuna", Some(2021), 7, 8, 9))))
    val tick = booted.projection.tick()
    tick.slotsBuilt shouldBe 1
    tick.slotsReused shouldBe first.slotsBuilt - 1
    tick.written shouldBe 1
    booted.showtimes shouldBe allShowtimes + (KinoMuza.displayName -> start.plusHours(9))
  }

  it should "rebuild after a restart a venue whose stored slot moved while the worker was down, though its listing did not" in {
    val w = World(whole = true)
    w.scrape(programme)
    w.projection.tick(); w.projection.tick(); w.projection.tick()
    // Something else wrote the stored film's slot at one venue: what it holds is no longer what the listing builds.
    val obcy = w.repository.findAll().find(_.title == "Obcy").get
    w.repository.upsert(obcy.id, CacheKey.stored(obcy.title, obcy.key(normalizer)), obcy.record.copy(data = obcy.record.data.map {
      case (source @ CinemaShowing(Rialto, _), slot) => source -> slot.copy(filmUrl = Some("https://example.org/obcy"))
      case other => other
    }))
    val booted = w.restarted
    val tick   = booted.projection.tick()
    tick.slotsBuilt shouldBe 1
    tick.written shouldBe 1
  }

  it should "write in full a film whose stored showtimes went astray, though its slots came from the memo" in {
    val w = World(whole = true)
    w.scrape(programme)
    w.projection.tick(); w.projection.tick()
    // The stored film loses its showtimes behind the projection's back; nothing it is built from moves.
    val obcy = w.repository.findAll().find(_.title == "Obcy").get
    w.repository.upsert(obcy.id, CacheKey.stored(obcy.title, obcy.key(normalizer)),
      obcy.record.copy(data = obcy.record.data.map { case (source, slot) => source -> slot.copy(showtimes = Nil) }))
    w.cache.rehydrate()
    w.showtimes should not be allShowtimes
    val tick = w.projection.tick()
    tick.slotsBuilt shouldBe 0
    tick.written shouldBe 1
    w.showtimes shouldBe allShowtimes
  }

  // One film at many venues: each venue's key read the film's prior slots, so a film showing at N venues was
  // scanned N times a tick — quadratic in the venues, and a US release shows at hundreds.
  it should "read a widely shown film's prior slots once a tick, not once per venue" in {
    val venues = Cinema.all.distinct.take(400)
    val w      = World(venues = venues)
    w.scrape(venues.map(c => c -> Seq(film(c, "Diuna", Some(2021), 1, 2, 3))).toMap)
    w.projection.tick(); w.projection.tick()
    val tick  = w.projection.tick()
    val draft = tick.phases.find(_.name == "draft").get
    info(f"draft over one film at ${venues.size} venues: ${draft.seconds}%.2fs, ${draft.allocatedBytes / 1e6}%.1f MB")
    tick.slotsBuilt shouldBe 0
    draft.allocatedBytes should be < 4_000_000L   // 7.2 MB scanning the film per venue, 2.2 MB once
  }

  it should "rebuild, writing a widely shown film that changed at one venue, only that venue — and serve every showtime" in {
    val venues = Cinema.all.distinct.take(400)
    // As production stores a film: its showtimes in `screenings`, its slots in `movie_slots`, the cache's stripped.
    val split  = new InMemoryMovieRepository(screenings = Some(new services.movies.InMemoryScreeningsRepository(_root_.tools.SpecClock.Pinned)),
      slots = Some(new services.movies.InMemorySlotsRepository(_root_.tools.SpecClock.Pinned)), normalizer = normalizer)
    val w      = World(split, venues = venues)
    w.scrape(venues.map(c => c -> Seq(film(c, "Diuna", Some(2021), 1, 2, 3))).toMap)
    w.projection.tick(); w.projection.tick()
    w.scrape(Map(venues.head -> Seq(film(venues.head, "Diuna", Some(2021), 1, 2, 3, 4))))
    val tick    = w.projection.tick()
    val compare = tick.phases.find(_.name == "compare").get
    info(f"compare, one of ${venues.size} venues changed: ${compare.seconds}%.2fs, ${compare.allocatedBytes / 1e6}%.1f MB")
    compare.allocatedBytes should be < 1_000_000L   // 1.9 MB rebuilding all 400 venues, 0.1 MB the one
    tick.written shouldBe 1
    w.showtimes shouldBe venues.flatMap(c => Seq(1, 2, 3).map(h => c.displayName -> start.plusHours(h.toLong))).toSet +
      (venues.head.displayName -> start.plusHours(4))
  }

  // A US projection held every listing's showtimes (1.7M, ~560 MB live with their rows) and again in every film's
  // built slots, through the whole tick: 18 back-to-back full GCs a projection, on a heap of 853 MB.
  "A scoped projection" should "draft no film when nothing moved since the last one wrote" in {
    val w = World()
    w.scrape(programme)
    w.projection.tick().scoped shouldBe false
    val again = w.projection.tick()
    again.scoped shouldBe true
    (again.slotsBuilt, again.slotsReused) shouldBe ((0, 0))
    again.wroteNothing shouldBe true
  }

  it should "draft only the film whose listing changed, rebuilding only the venue that moved, and write it with every showtime" in {
    val w = World()
    w.scrape(programme)
    w.projection.tick()
    // Diuna drafted once over what the first projection stored (the first was over no stored film, so its venues'
    // prior slots all moved with that projection's writes).
    w.scrape(Map(Helios -> Seq(film(Helios, "Lalka", Some(2026), 2), film(Helios, "Diuna", Some(2021), 5, 6))))
    w.projection.tick().written shouldBe 1
    w.scrape(Map(KinoMuza -> Seq(film(KinoMuza, "Diuna", Some(2021), 7, 8, 9))))
    val tick = w.projection.tick()
    tick.scoped shouldBe true
    (tick.slotsBuilt, tick.slotsReused) shouldBe ((1, 0))   // Kino Muza built; Helios kept as last drafted, not even looked up
    tick.written shouldBe 1
    w.showtimes shouldBe allShowtimes + (Helios.displayName -> start.plusHours(6)) + (KinoMuza.displayName -> start.plusHours(9))
  }

  it should "keep a film's unmoved venues as last drafted when another venue's scrape read its listings again unchanged" in {
    // A scrape reads every listing at its venue again: an unchanged one comes back an equal listing, another object, and
    // the index holds it under the new key object — in its cluster too. The film was drafted whole again for that
    // (worker-us: ~30k venue slots looked up per tick, 25 films drafted), and its write diffed every venue.
    // As production stores a film, so its write is a patch of the sources it may have moved (`ProjectedFilm.touched`).
    val w = World(new InMemoryMovieRepository(screenings = Some(new services.movies.InMemoryScreeningsRepository(_root_.tools.SpecClock.Pinned)),
      slots = Some(new services.movies.InMemorySlotsRepository(_root_.tools.SpecClock.Pinned)), normalizer = normalizer))
    w.scrape(programme)
    w.projection.tick()
    w.scrape(Map(Helios -> Seq(film(Helios, "Lalka", Some(2026), 2), film(Helios, "Diuna", Some(2021), 5, 6))))
    w.projection.tick().written shouldBe 1
    w.scrape(Map(Helios -> Seq(film(Helios, "Lalka", Some(2026), 2), film(Helios, "Diuna", Some(2021), 5, 6)),
      KinoMuza -> Seq(film(KinoMuza, "Diuna", Some(2021), 7, 8, 9))))
    val tick = w.projection.tick()
    tick.scoped shouldBe true
    (tick.slotsBuilt, tick.slotsReused) shouldBe ((1, 0))   // Kino Muza built; Helios kept as last drafted, not even looked up
    tick.changed.flatMap(_.touched).flatten.flatMap(models.Source.cinemaOf).toSet shouldBe Set(KinoMuza)
    w.showtimes shouldBe allShowtimes + (Helios.displayName -> start.plusHours(6)) + (KinoMuza.displayName -> start.plusHours(9))
  }

  "A projection" should "hold no listing's showtimes, nor any in the films it plans, and read rows only for the venues it builds" in {
    // As production stores a film: its showtimes in `screenings`, its slots in `movie_slots`, the cache's stripped.
    val w = World(new InMemoryMovieRepository(screenings = Some(new services.movies.InMemoryScreeningsRepository(_root_.tools.SpecClock.Pinned)),
      slots = Some(new services.movies.InMemorySlotsRepository(_root_.tools.SpecClock.Pinned)), normalizer = normalizer), whole = true)
    w.scrape(programme)
    val first = w.projection.tick()
    first.plan.get.films.flatMap(_.record.data.values).flatMap(_.showtimes) shouldBe empty
    w.showtimes shouldBe allShowtimes
    w.rowsRead.toSet shouldBe programme.keySet
    w.projection.tick()
    w.rowsRead.clear()
    w.projection.tick().wroteNothing shouldBe true
    w.rowsRead shouldBe empty
    w.scrape(Map(KinoMuza -> Seq(film(KinoMuza, "Diuna", Some(2021), 7, 8, 9))))
    w.projection.tick().written shouldBe 1
    w.rowsRead.toSet shouldBe Set(KinoMuza)
  }

  "A second projection over the same listings" should "write nothing (P2)" in {
    val w = World()
    w.scrape(programme)
    w.projection.tick()
    val before = w.repository.findAll().map(r => (r.id, r.key(normalizer), r.record)).toSet
    val again  = w.projection.tick()
    again.wroteNothing shouldBe true
    again.plan.get.regroupings.isEmpty shouldBe true
    w.repository.findAll().map(r => (r.id, r.key(normalizer), r.record)).toSet shouldBe before
  }

  "A projection that would take a film off the site" should "be refused for the guard's grace, then written" in {
    val w = World()
    w.scrape(programme)
    w.projection.tick()
    // Rialto and Multikino stop listing "Obcy": the film vanishes — a third of the site.
    w.scrape(Map(Rialto -> Seq(film(Rialto, "Diuna", Some(2021), 9)), Multikino -> programme(Multikino).take(1)))
    (1 to ProjectionGuard.Grace).foreach(_ => w.projection.tick().refused should not be empty)
    w.repository.findAll().map(_.title) should contain("Obcy")
    w.projection.tick().refused shouldBe None
    w.repository.findAll().map(_.title) should not contain "Obcy"
    w.cache.snapshot().map(_.title) should not contain "Obcy"
  }

  it should "be written at once when the films leaving have no showtime still to come, as they are on no card" in {
    val w = World()
    // "Obcy" screened yesterday (start − 40 h is before the clock) and is listed nowhere now.
    w.scrape(programme.map { case (c, fs) => c -> fs.map(f => if (f.movie.title == "Obcy") film(c, "Obcy", Some(1979), -40) else f) })
    w.projection.tick()
    w.scrape(Map(Rialto -> Seq(film(Rialto, "Diuna", Some(2021), 9)), Multikino -> programme(Multikino).take(1)))
    w.projection.tick().refused shouldBe None
    w.repository.findAll().map(_.title) should not contain "Obcy"
  }

  it should "name the films it would take off the site" in {
    val w = World()
    w.scrape(programme)
    w.projection.tick()
    w.scrape(Map(Rialto -> Seq(film(Rialto, "Diuna", Some(2021), 9)), Multikino -> programme(Multikino).take(1)))
    w.projection.tick().refused.get should include("Obcy")
  }

  /** TMDB down while a film is first matched: its details (`external_ids` among them) fail, so it is written with its
   *  TMDB id and nothing TMDB says about it. Announced then, its IMDb-id recovery searched with no original title and
   *  no director, missed, and was never asked again — the details landing later changed neither its TMDB nor its IMDb
   *  id. A film is announced once its TMDB answer is whole, and only then. */
  "A film whose TMDB details failed" should "be announced once they arrive, not while it lacks them" in {
    var tmdbDown = true
    val matched: (() => Seq[Listing]) => Option[IdentityProjection.Resolved] = read => ProjectionWorld.unmatched(read).map { r =>
      val decisions = r.resolution.decisions.zipWithIndex.map { case (d, i) =>
        ResolverDecision(d.members, Some(500 + i), 0.9, ResolverDecision.Basis.OwnMatch, Nil)() }
      r.copy(resolution = r.resolution.copy(decisions = decisions))
    }
    val w = new ProjectionWorld(new InMemoryMovieRepository(normalizer = normalizer), programme.keys.toSeq, clock, matched,
      details = (record, _) => Option.unless(tmdbDown)(record.copy(
        data = record.data + (models.Tmdb -> models.SourceData(title = Some("Original"))))))
    w.scrape(programme)
    val down = w.projection.tick()
    w.repository.findAll().flatMap(_.record.tmdbId) should have size 3
    w.projection.settled(down) shouldBe false
    w.announced shouldBe empty

    tmdbDown = false
    w.projection.settled(w.projection.tick()) shouldBe true
    w.announced.map(_.cleanTitle).sorted shouldBe Seq("Diuna", "Lalka", "Obcy")
    w.projection.tick()
    w.announced should have size 3 // announced once, not again by a projection that changes nothing
  }

  /** Verify scrape recording #23: a film asked of Filmweb under TMDB's spelling of its director alone missed, and the
   *  cinema's -- Filmweb's own, "Siergiej Paradżanow" -- reaching it in a later projection asked nothing again, so the
   *  miss stood until the next day's pass, while a whole resolve, the director there from the start, took the page. A
   *  projection's write re-asks what its change feeds, as a merge does; one that changes nothing asks nothing. */
  "A projected film a cinema's director reaches" should "re-ask Filmweb, whose search reads it, and nothing when nothing changed" in {
    val matched: (() => Seq[Listing]) => Option[IdentityProjection.Resolved] = read => ProjectionWorld.unmatched(read).map { r =>
      r.copy(resolution = r.resolution.copy(decisions = r.resolution.decisions.zipWithIndex.map { case (d, i) =>
        ResolverDecision(d.members, Some(500 + i), 0.9, ResolverDecision.Basis.OwnMatch, Nil)() }))
    }
    val w = new ProjectionWorld(new InMemoryMovieRepository(normalizer = normalizer), programme.keys.toSeq, clock, matched)
    w.scrape(programme)
    w.projection.tick()
    w.projection.tick(whole = true)
    w.retriggered.clear()
    w.scrape(Map(KinoApollo -> Seq(film(KinoApollo, "Lalka", Some(2026), 4).copy(director = Seq("Wojciech Has")))))
    w.projection.tick(whole = true)
    w.retriggered.filter(_._2.contains(services.movies.RetriggerKind.FilmwebRating)).map(_._1).distinct shouldBe Seq("Lalka")
    w.retriggered.clear()
    w.projection.tick(whole = true)
    w.retriggered shouldBe empty
  }

  /** Verify scrape recording #61: "Chłopcy z ferajny" (TMDB 769, no IMDb cross-reference in its record) was searched on
   *  IMDb as "(?)", its listing's year not in yet, and missed; the year (1990) reached it in a later projection, which
   *  wrote the film under its new key -- and compared it with nothing, the old row being under the old key, so its
   *  IMDb-id search was never asked again, while the next day's pass, the year there from the start, found tt0099685. A
   *  re-keyed film re-asks what its change feeds, its year and title among them, as a film rewritten in place does. */
  "A projected film whose year reaches it later" should "re-ask its IMDb-id search under the key the year gives it" in {
    val matched: (() => Seq[Listing]) => Option[IdentityProjection.Resolved] = read => ProjectionWorld.unmatched(read).map { r =>
      r.copy(resolution = r.resolution.copy(decisions = r.resolution.decisions.zipWithIndex.map { case (d, i) =>
        ResolverDecision(d.members, Some(500 + i), 0.9, ResolverDecision.Basis.OwnMatch, Nil)() }))
    }
    val w = new ProjectionWorld(new InMemoryMovieRepository(normalizer = normalizer), Seq(KinoApollo), clock, matched)
    w.scrape(Map(KinoApollo -> Seq(film(KinoApollo, "Lalka", None, 4))))
    w.projection.tick()
    w.projection.tick(whole = true)
    w.retriggered.clear()
    w.scrape(Map(KinoApollo -> Seq(film(KinoApollo, "Lalka", Some(2026), 4))))
    w.projection.tick(whole = true)
    w.retriggered.filter(_._2.contains(services.movies.RetriggerKind.ResolveImdbId)).map(_._1).distinct shouldBe Seq("Lalka")
  }

  // Step 6 (the owner, 2026-10-31): a take Pending -- decided on the inputs as they stand, an answer it reads not filed
  // yet -- is served as decided and marked provisional on the film the site serves; filed, the mark goes.
  "A film whose take is Pending" should "be written with its take, marked provisional, the mark gone once it is decided" in {
    var pending = true
    val matched: (() => Seq[Listing]) => Option[IdentityProjection.Resolved] = read => ProjectionWorld.unmatched(read).map { r =>
      val decisions = r.resolution.decisions.zipWithIndex.map { case (d, i) =>
        val lalka = d.members.exists(_.rawTitle == "Lalka")
        ResolverDecision(d.members, Some(500 + i), 0.9, ResolverDecision.Basis.OwnMatch, Nil,
          awaits = if (lalka && pending) Set(Question.FilmRecord(500 + i)) else Set.empty)() }
      r.copy(resolution = r.resolution.copy(decisions = decisions))
    }
    val w = new ProjectionWorld(new InMemoryMovieRepository(normalizer = normalizer), programme.keys.toSeq, clock, matched)
    w.scrape(programme)
    w.projection.tick()
    def provisional = w.repository.findAll().map(f => f.title -> f.record.tmdbProvisional).toMap
    provisional shouldBe Map("Lalka" -> Some(true), "Obcy" -> None, "Diuna" -> None)
    w.repository.findAll().find(_.title == "Lalka").flatMap(_.record.tmdbId) should not be empty   // served all the same

    pending = false
    w.projection.tick(whole = true)
    provisional.values.toSet shouldBe Set(None)
  }

  // the owner (2026-10-26): a deploy's backfill of the stored verdicts, a budget an apply at a time, goes on by itself —
  // it read on only as scrapes and answers came, or at the hourly reconcile
  "A projection whose agreement left a backlog" should "not be settled, so it is tried again" in {
    val w = new ProjectionWorld(new InMemoryMovieRepository(normalizer = normalizer), programme.keys.toSeq, clock)
    w.projection.settled(ProjectionTick(None, None, 0, 0, 0, 0, None)) shouldBe true
    w.projection.settled(ProjectionTick(None, None, 0, 0, 0, 0, None, backlog = true)) shouldBe false
  }

  /** The live alarm's input: a listing still published whose TMDB film a projection moved — lost, changed or gained — is
   *  reported and logged once, naming its venue, title, both films and the decision's reason. A listing leaving the
   *  schedule, and a projection that keeps every listing's film, report nothing. */
  "A projection's lines" should "name what set it off: the deploy's first projection, the period's, then what asked since the last" in {
    val w = World()
    w.scrape(programme)
    def triggers(run: => Any): Seq[String] = tools.LogCapture.thisThread(classOf[IdentityProjection].getName)(run)
      .flatMap(e => Option(e.getMDCPropertyMap.get("projection_trigger"))).distinct
    triggers(w.projection.tick()) shouldBe Seq("deploy")
    triggers(w.projection.tick()) shouldBe Seq("periodic")
    triggers(w.projection.tick(whole = true)) shouldBe Seq("periodic")
    w.scrape(Map(KinoMuza -> Seq(film(KinoMuza, "Diuna", Some(2021), 7, 8, 9))))
    w.projection.asked(IdentityProjection.Trigger.Scrape)
    w.projection.asked(IdentityProjection.Trigger.Answer)
    triggers(w.projection.tickChanged()) shouldBe Seq("answer+scrape")
    // asked for by nothing new: an unsettled projection run again
    triggers(w.projection.tickChanged()) shouldBe Seq("retry")
  }

  /** A take the model then vetoes is a take change like any other: the drop logs its `lost` line, naming the veto. UK
   *  Cineworld's "The Rings of Power Season 3 Ep 7" (2026-11-17..21) looked like a learned runtime veto dropping tmdb
   *  1828101 with no line; the veto had stood under the poster take all along, and the take ended with the listings
   *  departing (11-19) and returning, re-billed, at none (11-20): no billed listing's take moved. This pins that a veto
   *  dropping a billed listing's take is never silent. */
  "A projection whose model vetoes a listing's film" should "log the dropped take's line, decided by the veto" in {
    var vetoed = false
    val runtimeVeto = "Learned(runtime.gap >= 36 AND title in {none,overlap})"
    val decide: (() => Seq[Listing]) => Option[IdentityProjection.Resolved] = read => ProjectionWorld.unmatched(read).map { r =>
      r.copy(resolution = r.resolution.copy(decisions = r.resolution.decisions.map { d =>
        if (d.members.head.rawTitle == "Lalka" && vetoed)
          ResolverDecision(d.members, None, 1.0, ResolverDecision.Basis.Vetoed, Seq(s"vetoed by $runtimeVeto"))(
            DecisionTrace(None, Some(DecisionTrace.Veto(runtimeVeto, Some("Lalka"))), Map.empty))
        else ResolverDecision(d.members, Some(500 + d.members.head.rawTitle.length), 0.9, ResolverDecision.Basis.OwnMatch, Seq("own match"))()
      }))
    }
    val w = new ProjectionWorld(new InMemoryMovieRepository(normalizer = normalizer), programme.keys.toSeq, clock, decide)
    w.scrape(programme)
    w.projection.tick()
    w.takes.clear()
    vetoed = true
    val events = tools.LogCapture.thisThread(classOf[IdentityProjection].getName)(w.projection.tick())
    val lalka  = programme.toSeq.flatMap { case (cinema, films) => films.filter(_.movie.title == "Lalka").map(_ => cinema.displayName) }.sorted
    w.takes.filter(_.moved).map(t => (t.kind, t.listing.venue, t.listing.rawTitle, t.after)).sortBy(_._2) shouldBe
      lalka.map((TakeChange.Kind.Lost, _, "Lalka", None))
    val lines = events.filter(_.getFormattedMessage.startsWith("identity take change: lost"))
    lines.map(e => lalka.find(e.getFormattedMessage.contains).get).sorted shouldBe lalka
    lines.map(e => Option(e.getKeyValuePairs).fold(Map.empty[String, Any])(pairs =>
      scala.jdk.CollectionConverters.ListHasAsScala(pairs).asScala.map(p => p.key -> p.value).toMap)).foreach { line =>
      line("basis") shouldBe "Vetoed"
      line("decided_by") shouldBe "veto:learned-runtime-gap-36-and-title-in-none-overlap"
      line("tmdb_before") shouldBe 505
    }
  }

  "A projection that moves a listing's TMDB film" should "report and log the take change, a new listing joined, and nothing for expected churn" in {
    var takes = Map("Lalka" -> Option(501), "Obcy" -> Option(502), "Diuna" -> Option(503))
    val matched: (() => Seq[Listing]) => Option[IdentityProjection.Resolved] = read => ProjectionWorld.unmatched(read).map { r =>
      r.copy(resolution = r.resolution.copy(decisions = r.resolution.decisions.map { d =>
        val film = takes(d.members.head.rawTitle)
        ResolverDecision(d.members, film, if (film.isDefined) 0.9 else 0.4,
          if (film.isDefined) ResolverDecision.Basis.OwnMatch else ResolverDecision.Basis.BelowThreshold,
          Seq(s"because ${d.members.head.rawTitle}", "the resolver's step", s"corrected ${d.members.head.rawTitle}"))()
      }))
    }
    val w = new ProjectionWorld(new InMemoryMovieRepository(normalizer = normalizer), programme.keys.toSeq, clock, matched)
    w.scrape(programme)
    w.projection.tick().refused shouldBe None
    // a first projection matches: it decides every listing, and moves none
    w.takes.map(_.kind).distinct shouldBe Seq(TakeChange.Kind.Decided)
    w.takes.map(t => t.listing.venue -> t.listing.rawTitle).toSet shouldBe
      programme.toSeq.flatMap { case (cinema, films) => films.map(cinema.displayName -> _.movie.title) }.toSet
    w.takes.clear()
    w.projection.tick()
    w.takes shouldBe empty // nor does a projection that keeps every film

    // Lalka loses its film and Obcy is taken as another; KinoMuza drops Diuna and starts Obcy — churn, not a take change.
    takes = takes ++ Map("Lalka" -> None, "Obcy" -> Some(602))
    w.scrape(Map(KinoMuza -> Seq(film(KinoMuza, "Obcy", Some(1979), 9, 10))))
    val events = tools.LogCapture.thisThread(classOf[IdentityProjection].getName)(w.projection.tick().refused shouldBe None)
    val logged = events.map(_.getFormattedMessage).filter(_.startsWith("identity take change"))
    w.takes.filter(_.moved).map(t => (t.kind, t.listing.venue, t.listing.rawTitle, t.before, t.after)).sortBy(t => (t._3, t._2)) shouldBe Seq(
      (TakeChange.Kind.Lost, Helios.displayName, "Lalka", Some(501), None), (TakeChange.Kind.Lost, KinoApollo.displayName, "Lalka", Some(501), None),
      (TakeChange.Kind.Lost, Multikino.displayName, "Lalka", Some(501), None),
      (TakeChange.Kind.Changed, Rialto.displayName, "Obcy", Some(502), Some(602)),
      (TakeChange.Kind.Changed, Multikino.displayName, "Obcy", Some(502), Some(602)))
    // KinoMuza's Obcy is new to the films: joined to the match its cluster already was; every change carries its bases
    w.takes.filterNot(_.moved).map(t => (t.kind, t.listing.venue, t.listing.rawTitle, t.after, t.basisAfter)) shouldBe Seq(
      (TakeChange.Kind.Joined, KinoMuza.displayName, "Obcy", Some(602), Some(ResolverDecision.Basis.OwnMatch)))
    w.takes.find(t => t.listing.venue == Helios.displayName).map(t => (t.basisBefore, t.basisAfter)) shouldBe
      Some((Some(ResolverDecision.Basis.OwnMatch), Some(ResolverDecision.Basis.BelowThreshold)))
    logged should have size 6 // a line per take, and the tick's summary
    logged.find(_.contains(Rialto.displayName)).get should (include("changed") and include("Obcy") and include("tmdb 502") and include("tmdb 602") and
      include("OwnMatch: corrected Obcy: because Obcy"))

    // Each line's facts are FIELDS (VictoriaLogs indexes them: `kind:lost | stats by (basis) count()`), with the take
    // before, the listing's own facts, and a command that replays the listing; every line of the tick shares its id.
    def fieldsOf(e: ch.qos.logback.classic.spi.ILoggingEvent): Map[String, Any] =
      Option(e.getKeyValuePairs).fold(Map.empty[String, Any])(pairs =>
        scala.jdk.CollectionConverters.ListHasAsScala(pairs).asScala.map(p => p.key -> p.value).toMap)
    val lost = events.find(e => e.getFormattedMessage.startsWith("identity take change: lost") &&
      e.getFormattedMessage.contains(Helios.displayName)).map(fieldsOf).get
    lost("kind") shouldBe "lost"
    lost("venue") shouldBe Helios.displayName
    lost("listing") shouldBe "Lalka"
    lost("tmdb_before") shouldBe 501
    lost.get("tmdb_after") shouldBe None
    lost("basis") shouldBe "BelowThreshold"
    lost("confidence") shouldBe 0.4
    lost("previous_basis") shouldBe "OwnMatch"
    lost("previous_confidence") shouldBe 0.9
    lost("previous_reason") shouldBe "corrected Lalka"
    lost("listing_year") shouldBe 2026
    lost("repro").toString should startWith(s"scripts/identity-slice pl --key '${Helios.displayName}|Lalka'")
    // which stage and rule decided it, before and now, and what set the projection off: ids a query groups by
    lost("stage") shouldBe "model"
    lost("decided_by") shouldBe "pooled:no-film"
    lost("previous_decided_by") shouldBe "accept:joined"
    lost("trigger") shouldBe "periodic"
    // nothing Lalka's take stood on moved and the decision did: the code's, what the build alert pages on
    lost("cause") shouldBe "code"
    val summary = events.find(_.getFormattedMessage.startsWith("identity take change: summary")).get
    summary.getFormattedMessage should include("5 take changes (changed 2, lost 3)")
    fieldsOf(summary)("lost") shouldBe 3
    fieldsOf(summary)("changed") shouldBe 2
    fieldsOf(summary)("by_basis") shouldBe "BelowThreshold 3, OwnMatch 2"
    val ids = events.filter(_.getFormattedMessage.startsWith("identity ")).map(_.getMDCPropertyMap.get("projection_id")).distinct
    ids should have size 1
    ids.head should not be null

    w.takes.clear()
    takes = takes + ("Lalka" -> Some(501))
    w.projection.tick()
    w.takes.map(_.kind).distinct shouldBe Seq(TakeChange.Kind.Gained)
    w.takes should have size 3
    // Lalka's three listings got back the film the last projection took from them: three flips, each a take lost and
    // regained, the model stage dropping and restoring it (the prod flip monitor's count)
    w.reversed.map(r => (r.change.listing.venue, r.pattern, r.droppedBy, r.restoredBy, r.flip)).sortBy(_._1) shouldBe
      Seq(Helios, KinoApollo, Multikino).map(_.displayName).sorted.map((_, "film-none-film", "model", "model", true))
  }

  /** The flip monitor across a restart ([[TakeReversals]] seeded from the take history at construction): an OOM or a
   *  SIGKILL between a take's loss and its return used to forget the loss, so the reversal was never counted. A loss a
   *  deploy's (or a restart's) boot projection made keeps that mark: its reversal is no flip, as within a process. */
  "A take lost before a worker restart and regained after it" should "count as a reversal, and as no flip when a boot projection lost it" in {
    var takes = Map("Lalka" -> Option(501), "Obcy" -> Option(502), "Diuna" -> Option(503))
    val matched: (() => Seq[Listing]) => Option[IdentityProjection.Resolved] = read => ProjectionWorld.unmatched(read).map { r =>
      r.copy(resolution = r.resolution.copy(decisions = r.resolution.decisions.map { d =>
        val film = takes(d.members.head.rawTitle)
        ResolverDecision(d.members, film, if (film.isDefined) 0.9 else 0.4,
          if (film.isDefined) ResolverDecision.Basis.OwnMatch else ResolverDecision.Basis.BelowThreshold, Seq("because"))()
      }))
    }
    val time = new tools.MutableClock(Instant.parse("2026-09-26T10:00:00Z"))
    val w = new ProjectionWorld(new InMemoryMovieRepository(normalizer = normalizer), programme.keys.toSeq, time, matched)
    w.scrape(programme)
    w.projection.tick()   // the boot's: decides every listing
    time.advanceSeconds(600)
    takes = takes + ("Lalka" -> None)
    w.projection.tick()   // a periodic one loses Lalka's take at its three venues
    w.takes.filter(_.moved).map(_.listing.rawTitle).distinct shouldBe Seq("Lalka")

    // killed (no shutdown hook): a new worker over the same stores; its boot projection moves nothing
    val after = w.restarted
    after.projection.tick()
    after.takes.filter(_.moved) shouldBe empty
    time.advanceSeconds(2 * 3600)
    takes = takes + ("Lalka" -> Some(501))
    after.projection.tick()
    after.reversed.map(r => (r.change.listing.venue, r.pattern, r.flip, r.oscillation, r.cause)).sortBy(_._1) shouldBe
      Seq(Helios, KinoApollo, Multikino).map(_.displayName).sorted.map((_, "film-none-film", true, false, "RULE"))

    // lost by a boot projection (a deploy's, or a restart's), regained after the next restart: a reversal, and no flip
    time.advanceSeconds(600)
    val booted = after.restarted
    takes = takes + ("Lalka" -> None)
    booted.projection.tick()
    booted.takes.filter(_.moved).map(_.trigger).distinct shouldBe Seq(Some("deploy"))
    val again = booted.restarted
    time.advanceSeconds(600)
    again.projection.tick()
    time.advanceSeconds(600)
    takes = takes + ("Lalka" -> Some(501))
    again.projection.tick()
    again.reversed.map(r => (r.flip, r.cause)).distinct shouldBe Seq((false, "DEPLOY/RESTART"))
  }

  /** A worker deploy blanked listings that showed a film (prod UK 2026-12-04T06:54, build 85126cf5: 299 listings still
   *  published moved off their film onto none in one tick): after a restart no cluster has a settled take
   *  (`agreement.StandingTakes` keeps none across it), so a cluster whose take waits is served no film (R1), and the
   *  projection wrote that none over the film the site showed. The owner (2026-12-05): hold only the blanking writes, per
   *  cluster -- the store shows the old film until the cluster settles, then the settled take, each listing changing at
   *  most once. */
  "A deploy's projection" should "keep a waiting cluster's listings on their film until it settles, then move each once" in {
    // Lalka's cluster: its take, and whether it waits not settled since the worker started (what the agreement says)
    var take    = Option(501)
    var waiting = false
    val matched: (() => Seq[Listing]) => Option[IdentityProjection.Resolved] = read => ProjectionWorld.unmatched(read).map { r =>
      r.copy(resolution = r.resolution.copy(decisions = r.resolution.decisions.map { d =>
        val film = if (d.members.head.rawTitle == "Lalka") take else Some(d.members.head.rawTitle.length)
        ResolverDecision(d.members, film, 0.9, ResolverDecision.Basis.OwnMatch, Seq("because"))()
      }))
    }
    val unsettled = (d: ResolverDecision) => waiting && d.members.head.rawTitle == "Lalka"
    val lalka = Seq(Multikino, Helios, KinoApollo).map(_.displayName).sorted
    // what the site shows for each Lalka listing: the TMDB film of each stored film holding its slot (none: unplaced)
    def shown(w: ProjectionWorld): Seq[(String, Seq[Option[Int]])] = lalka.map { venue =>
      venue -> w.repository.findAll().filter(_.record.data.keys.exists {
        case CinemaShowing(c, key) => c.displayName == venue && key.contains("lalka")
        case _                     => false
      }).map(_.record.tmdbId)
    }
    val w = new ProjectionWorld(new InMemoryMovieRepository(normalizer = normalizer), programme.keys.toSeq, clock, matched,
      unsettledSinceBoot = unsettled)
    w.scrape(programme)
    w.projection.tick()
    shown(w) shouldBe lalka.map(_ -> Seq(Some(501)))

    // deployed: no cluster has settled yet, and Lalka's waits -- served no film (R1). The site keeps showing 501.
    val deployed = w.restarted
    take = None
    waiting = true
    deployed.projection.tick().refused shouldBe None
    shown(deployed) shouldBe lalka.map(_ -> Seq(Some(501)))
    deployed.takes.filter(_.listing.rawTitle == "Lalka") shouldBe empty

    // settled on the same film: nothing to write, no change
    take = Some(501)
    waiting = false
    deployed.projection.tick()
    shown(deployed) shouldBe lalka.map(_ -> Seq(Some(501)))
    deployed.takes.filter(_.listing.rawTitle == "Lalka") shouldBe empty

    // the next deploy settles it on another film: each listing changes once, straight from 501 to 601
    val again = deployed.restarted
    take = None
    waiting = true
    again.projection.tick()
    shown(again) shouldBe lalka.map(_ -> Seq(Some(501)))
    take = Some(601)
    waiting = false
    again.projection.tick()
    again.projection.tick()
    shown(again) shouldBe lalka.map(_ -> Seq(Some(601)))
    again.takes.filter(_.listing.rawTitle == "Lalka").map(t => (t.listing.venue, t.before, t.after)).sortBy(_._1) shouldBe
      lalka.map((_, Some(501), Some(601)))

    // and one more settles it on no film at all: a real withdrawal, written once the cluster settled
    val last = again.restarted
    take = None
    waiting = true
    last.projection.tick()
    shown(last) shouldBe lalka.map(_ -> Seq(Some(601)))
    waiting = false
    last.projection.tick()
    last.projection.tick()
    shown(last).flatMap(_._2).flatten shouldBe empty
    last.takes.filter(_.listing.rawTitle == "Lalka").map(t => (t.listing.venue, t.before, t.after)).sortBy(_._1) shouldBe
      lalka.map((_, Some(601), None))
  }

  /** Why a take moved, for the build alert to page only on the code's: PL "Kupiłem motocykl, który jest wampirem"
   *  (2026-10-24 18:51Z) — eleven listings rested on Kino Pionier 1907's year and director, its one screening passed, the
   *  scrape dropped it and the take went with it: the evidence's, and right. The same inputs decided otherwise by a new
   *  build's first projection are the code's. */
  "A take change's cause" should "be the evidence's when a listing the take rested on leaves, the code's on unchanged inputs after a deploy" in {
    var takes = Map("Lalka" -> Option(501), "Obcy" -> Option(502), "Diuna" -> Option(503))
    // Lalka's film rests on Helios's listing alone: without it, no film
    val matched: (() => Seq[Listing]) => Option[IdentityProjection.Resolved] = read => ProjectionWorld.unmatched(read).map { r =>
      val helios = read().exists(l => l.key.venue == Helios.displayName && l.key.rawTitle == "Lalka")
      r.copy(resolution = r.resolution.copy(decisions = r.resolution.decisions.map { d =>
        val title = d.members.head.rawTitle
        val film  = if (title == "Lalka" && !helios) None else takes(title)
        ResolverDecision(d.members, film, 0.9, if (film.isDefined) ResolverDecision.Basis.OwnMatch else ResolverDecision.Basis.NoCandidate, Nil)()
      }))
    }
    val w = new ProjectionWorld(new InMemoryMovieRepository(normalizer = normalizer), programme.keys.toSeq, clock, matched)
    w.scrape(programme)
    w.projection.tick()
    w.takes.clear()

    // Helios drops Lalka: the two Lalka listings left lose the film it rested on — written once the shrink guard's grace
    // is spent, the listing's leaving read by a projection the guard held back
    w.scrape(Map(Helios -> Seq(film(Helios, "Diuna", Some(2021), 5))))
    val events = tools.LogCapture.thisThread(classOf[IdentityProjection].getName)(
      Iterator.continually(w.projection.tick()).take(ProjectionGuard.Grace + 1).exists(_.refused.isEmpty) shouldBe true)
    w.takes.filter(_.moved).map(t => (t.listing.venue, t.kind, t.cause)).sortBy(_._1) shouldBe Seq(
      (KinoApollo.displayName, TakeChange.Kind.Lost, Some(TakeChange.Cause.Evidence)),
      (Multikino.displayName, TakeChange.Kind.Lost, Some(TakeChange.Cause.Evidence)))
    val lines = events.filter(_.getFormattedMessage.startsWith("identity take change: lost"))
    lines should have size 2
    lines.foreach(_.getFormattedMessage should include("; cause evidence"))
    w.takes.clear()

    // A new build over the same store and listings takes Obcy as another film: nothing it stood on moved
    takes = takes + ("Obcy" -> Some(602))
    val deployed = w.restarted
    deployed.projection.tick().refused shouldBe None
    deployed.takes.filter(_.moved).map(t => (t.listing.venue, t.kind, t.cause)).sortBy(_._1) shouldBe Seq(
      (Rialto.displayName, TakeChange.Kind.Changed, Some(TakeChange.Cause.Code)),
      (Multikino.displayName, TakeChange.Kind.Changed, Some(TakeChange.Cause.Code)))
  }

  /** A move the store declines is retried by the next projection: each change counted once, as the store took it — the
   *  film parked without its TMDB id, then written — never on every try. */
  it should "count a take change once for each change the store took, never on a retry" in {
    var takes   = Map("Lalka" -> Option(501), "Obcy" -> Option(502), "Diuna" -> Option(503))
    var decline = false
    val matched: (() => Seq[Listing]) => Option[IdentityProjection.Resolved] = read => ProjectionWorld.unmatched(read).map { r =>
      r.copy(resolution = r.resolution.copy(decisions = r.resolution.decisions.map { d =>
        ResolverDecision(d.members, takes(d.members.head.rawTitle), 0.9, ResolverDecision.Basis.OwnMatch, Nil)()
      }))
    }
    val store = new InMemoryMovieRepository(normalizer = normalizer) {
      override def upsert(film: models.FilmId, key: CacheKey, e: models.MovieRecord): services.movies.WriteOutcome =
        if (decline && e.tmdbId.contains(602)) services.movies.WriteOutcome.Declined("store refused") else super.upsert(film, key, e)
    }
    val w = new ProjectionWorld(store, programme.keys.toSeq, clock, matched)
    w.scrape(programme)
    w.projection.tick()
    w.takes.clear()   // every listing decided
    takes = takes + ("Obcy" -> Some(602))
    decline = true
    w.projection.tick()
    // declined: the store holds the film parked, without its TMDB id — what the site shows, its two listings lost, once
    w.takes.map(t => (t.kind, t.listing.rawTitle, t.before, t.after)).distinct shouldBe Seq((TakeChange.Kind.Lost, "Obcy", Some(502), None))
    w.takes should have size 2
    w.takes.clear()
    w.projection.tick()
    w.takes shouldBe empty // declined again: nothing moved on the site
    decline = false
    w.projection.tick()
    w.projection.tick()
    w.takes.map(t => (t.kind, t.listing.rawTitle, t.before, t.after)).distinct shouldBe Seq((TakeChange.Kind.Gained, "Obcy", None, Some(602)))
    w.takes should have size 2 // its two listings, once
  }

  /** A country's first projection fetches the TMDB details of every film it matched (~2,250 on a US
   *  boot): one at a time, it waited on each in a row. */
  "A projection's TMDB details" should "be fetched side by side, each onto its own draft" in {
    val drafts = (1 to 4).map(i => FilmDraft(i.toLong, None, Nil, models.MovieRecord(tmdbId = Some(100 + i)), s"Film $i")) :+
      FilmDraft(5L, None, Nil, models.MovieRecord(), "Unmatched")
    // Each fetch waits for another to be under way: fetched one at a time, the first never returns.
    val together = new java.util.concurrent.CyclicBarrier(2)
    val fetched  = services.identityprojection.ProjectionDrafter.detailed(drafts, (record, film) => {
      if (film <= 102) together.await(SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS)
      Some(record.copy(imdbId = Some(s"tt$film")))
    })
    fetched.map(_.record.imdbId) shouldBe Seq(Some("tt101"), Some("tt102"), Some("tt103"), Some("tt104"), None)
    fetched.map(_.anchor) shouldBe drafts.map(_.anchor)
  }
}

package services.identity

import scala.language.adhocExtensions // VenueSlotMemo is closed on purpose (identity main stays untouched): the spec extends it once

import services.movies.ProjectedRows

import models.{CacheKey, FilmId, TmdbId}

import tools.SpecPool
import services.identityprojection.{IdentityProjection, ProjectionTick}
import tools.SpecClock.given

import models.{Cinema, CinemaCityChain, CinemaCityKinepolis, CinemaMovie, CinemaShowing, Helios, KinoApollo, KinoMuza, KinoPalacowe, Movie, MovieRecord, Multikino, Rialto, Showtime, Source, SourceData, Tmdb, ListingKey}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.{InMemoryMovieRepository, VenuePageFacts}
import java.time.{Clock, Instant, LocalDateTime, ZoneOffset}
import scala.util.Random
import services.identity.vocabulary.Question
import services.identity.measures.{DecisionTrace, Listing, Resolution, ResolverDecision}
import ratchets.testsupport.ThePoint.thePoint

/**
 * A projection of a SCOPE — only the films its changes reach ([[ProjectionScope]]) — leaves the store exactly as a
 * projection of the whole corpus would, tick after tick, whatever moves: listings added, gone and re-scraped, the
 * resolver merging, splitting and re-matching clusters (two clusters of one TMDB film joined), TMDB films and
 * unmatched clusters of one title and year contending for one key, a venue's two films of one slot title (Belle 2013 and
 * 2021), TMDB details that fail and are fetched again, other writers changing a stored film (a rating, a chain's
 * network slot), venues emptied past the shrink guard, and the worker restarting.
 *
 * Two worlds take the same scrapes, decisions, details and outside writes: one projects as production does (a scope
 * each tick, the whole corpus every [[IdentityProjection.ScopedBetweenWhole]] + 1), the other the whole corpus every
 * tick. After each tick their stores, FilmId maps, announcements and refusals must be identical — a film the scope
 * missed is a film the two stores disagree on. The whole world also checks each tick against the scope it would have
 * drafted, and must find no drift.
 *
 * With no other writer, a third world starts from scratch after every tick — no stored film, no FilmId map — over the
 * listings the scoped world holds: each of its films' records must equal the scoped world's, field for field (the
 * films' ids and keys are names, and differ). What a record holds is worked out from the inputs as they are now, never
 * kept because an earlier projection wrote it.
 */
class ScopedProjectionEquivalenceSpec extends AnyFlatSpec with Matchers {

  private val normalizer = ProjectionWorld.normalizer
  private val clock      = Clock.fixed(Instant.parse("2026-09-26T10:00:00Z"), ZoneOffset.UTC)
  private val start      = LocalDateTime.of(2026, 9, 27, 18, 0)
  private val venues: Seq[Cinema] = Seq(Multikino, Helios, KinoApollo, Rialto, KinoMuza, KinoPalacowe, CinemaCityKinepolis)

  /** A title a venue may publish: its year and director as the venue prints them. Lalka and Diuna each twice — one
   *  slot title, two films a venue tells apart by year and director — and Lalka once decorated. */
  private val titles: Seq[(String, Option[Int], Option[String])] = Seq(
    ("Lalka", Some(2026), Some("Maciej Kawalski")), ("Lalka", Some(1968), Some("Wojciech Has")), ("Lalka 2D", Some(2026), None),
    ("Obcy", Some(1979), None), ("Diuna", Some(2021), Some("Denis Villeneuve")), ("Diuna", Some(1984), Some("David Lynch")),
    ("Belle", Some(2013), Some("Amma Asante")), ("Belle", Some(2021), Some("Mamoru Hosoda")), ("Nosferatu", None, None))

  /** What TMDB answers for each film the scenario matches to: two films of one title and year (1, 2), so their keys
   *  contend. */
  private val tmdb: Map[Int, (String, Int)] =
    Map(1 -> ("Lalka", 2026), 2 -> ("Lalka", 2026), 3 -> ("Obcy", 1979), 4 -> ("Diuna", 2021), 5 -> ("Belle", 2013), 6 -> ("Belle", 2021))

  /** One scenario: the venues' programmes, how the resolver groups listings and matches each group, and the tick. */
  private final class Scenario(rng: Random) {
    val programme = scala.collection.mutable.Map.empty[Cinema, Vector[CinemaMovie]]
    private val defaultGroup = scala.collection.mutable.Map.empty[String, Int]
    val groupOf  = scala.collection.mutable.Map.empty[ListingKey, Int]
    val filmOf   = scala.collection.mutable.Map.empty[Int, Option[Int]]
    /** The groups whose take awaits an answer (`ResolverDecision.awaits`): served provisional (step 6). */
    var pending  = Set.empty[Int]
    var tick     = 0
    /** Whether TMDB fails one film in four (by film and tick); a film whose details failed is drafted again each tick. */
    var failing  = true
    /** The TMDB films the store refuses to write a film as: the projection parks it without its TMDB id, and retries. */
    var declining = Set.empty[TmdbId]
    /** Whether a group matched to no film is decided with what the projection links it by: a fallback film, a lean, a
     *  question not answered yet — each drawn again as the group is matched again. Never a stand on Filmweb's id: the
     *  Filmweb page of a film TMDB has no record of is also Filmweb's own search's (`TmdbLessRatingLinks`), which the
     *  record does not tell apart, so a page a stand linked stays until that writer judges it again. */
    var linked = false
    val linkOf = scala.collection.mutable.Map.empty[Int, ResolverDecision => ResolverDecision]
    /** Whether every listing prints its year, director and poster. A venue slot carries a field its listing leaves out from the
     *  slot it is built over (`CinemaSlotBuilder`'s prior slot): the venue slot code's, versioned on its own
     *  (`VenueSlotMemo.codeVersion`), and not yet a function of current inputs alone. */
    var fullRows = false
    private var groups = 0

    def newGroup(): Int = { groups += 1; filmOf(groups) = pickFilm(); if linked then linkOf(groups) = pickLinks(); groups }
    def pickLinks(): ResolverDecision => ResolverDecision = {
      val fallback = rng.nextInt(3) match {
        case 0 => Some(ResolverDecision.Fallback("imdb", s"tt00${1000 + rng.nextInt(3)}0", 0.4))
        case 1 => Some(ResolverDecision.Fallback("wikidata", s"Q${100 + rng.nextInt(3)}", 1.0))
        case _ => None
      }
      val leaning    = Option.when(rng.nextBoolean())(ResolverDecision.Leaning(TmdbId(51010), 1360887 + rng.nextInt(2)))
      val unanswered = rng.nextInt(2)
      d => d.copy(fallback = fallback, leaning = leaning, unanswered = unanswered)(DecisionTrace.Empty)
    }
    def pickFilm(): Option[Int] = if rng.nextInt(3) == 0 then None else Some(1 + rng.nextInt(6))
    def group(l: Listing): Int = groupOf.getOrElse(l.key,
      defaultGroup.getOrElseUpdate(s"${normalizer.sanitize(l.cleanTitle)}|${l.year}|${l.directors.mkString}", newGroup()))

    /** The resolver: one decision per group. */
    val resolve: (() => Seq[Listing]) => Option[IdentityProjection.Resolved] = read => {
      val listings = read()
      val decisions = listings.distinctBy(_.key).groupBy(group).toSeq.map { case (g, ls) =>
        val film = filmOf(g)
        val decided = ResolverDecision(ls.map(_.key).sorted, film.map(TmdbId(_)), 0.9,
          if film.isDefined then ResolverDecision.Basis.OwnMatch else ResolverDecision.Basis.NoCandidate, Nil,
          awaits = if pending(g) then Set(Question.FilmRecord(TmdbId(g))) else Set.empty)()
        if film.isEmpty then linkOf.get(g).fold(decided)(_(decided)) else decided
      }.sortBy(_.members.head)(using ListingKey.ordering)
      Some(IdentityProjection.Resolved(Resolution(decisions, listings.size, decisions.zipWithIndex.flatMap { case (d, i) => d.members.map(_ -> i) }.toMap,
        Nil, Nil, 0, 0, 0, 0, 0, Map.empty), listings.map(_.key).toSet))
    }

    /** TMDB's details, failing for one film in four on a given tick — fetched again by a later projection. */
    val details: (MovieRecord, TmdbId) => Option[MovieRecord] = (record, film) =>
      Option.unless(failing && (film.value + tick) % 4 == 0)(tmdb(film.value)).map { case (title, year) =>
        record.copy(data = record.data + (Tmdb -> SourceData(title = Some(title), releaseYear = Some(year))))
      }

    def listing(cinema: Cinema): CinemaMovie = {
      val printed = if fullRows then titles.filter { case (_, year, director) => year.isDefined && director.isDefined } else titles
      val (title, year, director) = printed(rng.nextInt(printed.size))
      val page  = Option.when(rng.nextBoolean())(s"https://${cinema.pillName.toLowerCase(java.util.Locale.ROOT)}/${normalizer.sanitize(title)}-${year.getOrElse(0)}")
      val hours = (0 until 1 + rng.nextInt(4)).map(_ => rng.nextInt(24 * 6)).distinct.sorted
      // printing a poster wherever it prints its year and director: one a row leaves out is carried from the slot built over
      val poster = Option.when(fullRows)(s"https://posters/${rng.nextInt(1000)}.jpg")
      CinemaMovie(Movie(title, releaseYear = year), cinema, poster, page, None, Nil, director.toSeq, hours.map(h => Showtime(start.plusHours(h.toLong), None)))
    }

    /** `row` printed again by its venue under its own listing key — its title, year, director and page — with another
     *  poster and other showtimes: two rows the listings' order ties, one of which a slot is built over. */
    def twin(row: CinemaMovie): CinemaMovie =
      row.copy(posterUrl = Some(s"https://posters/${rng.nextInt(1000)}.jpg"), showtimes = listing(row.cinema).showtimes)
  }

  // Production's storage shape: showtimes in `screenings`, venue slots in `movie_slots`.
  private def world(s: Scenario, scopedBetweenWhole: Int, clock: Clock = clock, memo: Long => VenueSlotMemo = new VenueSlotMemo(_)) =
    new ProjectionWorld(new InMemoryMovieRepository(screenings = Some(new services.movies.InMemoryScreeningsRepository()),
      slots = Some(new services.movies.InMemorySlotsRepository()), normalizer = normalizer) {
        override def upsert(film: models.FilmId, key: CacheKey, e: MovieRecord): services.movies.WriteOutcome =
          if e.tmdbId.exists(s.declining) then services.movies.WriteOutcome.Declined("store refused") else super.upsert(film, key, e)
      }, venues, clock, s.resolve, s.details, scopedBetweenWhole = scopedBetweenWhole, slotMemoOf = memo)

  /** Everything a world stores: every film's id, key, title, year and record, and every slot's showtimes. */
  private def stored(w: ProjectionWorld) = w.repository.findAll().sortBy(_.id.value).map { r =>
    (r.id, r.key(normalizer), r.title, r.year, r.record,
      r.record.data.toSeq.collect { case (s: CinemaShowing, sd) => s"${s.cinema.displayName}|${s.titleKey}" -> sd.showtimes.map(_.dateTime) }.sortBy(_._1))
  }

  private def render(film: (models.FilmId, String, String, Option[Int], MovieRecord, Seq[(String, Seq[LocalDateTime])])): String = {
    val (id, key, title, year, record, slots) = film
    s"$id $key '$title' $year tmdb=${record.tmdbId} attempt=${record.tmdbAttempt.isDefined} imdb=${record.imdbRating} " +
      s"sources=${record.data.keys.map(_.toString).toSeq.sorted.mkString(",")} slots=${slots.map { case (k, ts) => s"$k:${ts.size}" }.mkString(",")}"
  }

  /** A scenario seeded `seed` whose every venue lists two films, scraped into a world projecting whole every `scopedBetweenWhole` ticks. */
  private def scrapedTwoEach(seed: Int, scopedBetweenWhole: Int) = {
    val s = new Scenario(new Random(seed))
    val w = world(s, scopedBetweenWhole)
    venues.foreach(c => s.programme(c) = Vector.fill(2)(s.listing(c)))
    w.scrape(s.programme.toMap)
    (s, w)
  }

  /** The index built afresh from the listings the intake holds, the decisions the scenario resolves them to and the cache's films. */
  private def indexBuiltAfresh(w: ProjectionWorld, s: Scenario, counters: FilmIdCounters) = {
    val listings = w.intake.projectedByVenue(venues).flatMap(_._2)
    val resolved = s.resolve(() => listings.map(_.listing)).get
    val held     = resolved.listings.toSet
    ProjectionIndexing.index(listings.filter(l => held(l.listing.key)), resolved.resolution, w.cache.snapshot(), counters, normalizer)
  }

  /** The index the projection kept, moved where its inputs moved, against the index built afresh from the corpus as it
   *  now stands — the store with this tick's writes, the listings, the decisions: entry for entry. */
  private def indexAsBuilt(w: ProjectionWorld, s: Scenario): Unit = {
    val counters = FilmIdCounters.of(w.filmIds.allChecked().required).toOption.get
    val kept     = w.projection.keptIndex(counters)
    val built    = indexBuiltAfresh(w, s, counters)
    withClue("the kept index's listings: ")(kept.byKey shouldBe built.byKey)
    withClue("the kept index's stored films: ")(kept.storedById.keySet shouldBe built.storedById.keySet)
    kept.storedById.foreach { case (id, r) =>
      val b = built.storedById(id)
      withClue(s"the kept index's stored film $id: ")((r.key(normalizer), models.ShowtimesDigest.leanEqual(r.record, b.record)) shouldBe
        ((b.key(normalizer), true)))
    }
    withClue("the kept index's previous films: ")(kept.previousOf shouldBe built.previousOf)
    withClue("the kept index's films' listings: ")(kept.listingsOf shouldBe built.listingsOf)
    withClue("the kept index's clusters: ")(kept.clusters shouldBe built.clusters)
    withClue("the kept index's listings' clusters: ")(kept.clusterOf shouldBe built.clusterOf)
    withClue("the kept index's FilmId map: ")((kept.covered.entries, kept.additions) shouldBe ((built.covered.entries, built.additions)))
  }

  /** Each published listing's stored film's TMDB id as the store stands now (`previousOf` of the index built afresh),
   *  and each listing's cluster's listings. */
  private def placed(w: ProjectionWorld, s: Scenario): (Map[ListingKey, Option[TmdbId]], Map[ListingKey, Set[ListingKey]]) = {
    val counters = FilmIdCounters.of(w.filmIds.allChecked().required).toOption.get
    val built    = indexBuiltAfresh(w, s, counters)
    (built.previousOf.map { case (k, ref) => k -> ref.tmdbId }, built.clusterOf.map { case (k, id) => k -> built.clusters(id).members })
  }

  /** The change list a tick must emit, read off the store before and after it: every listing on a stored film after
   *  whose TMDB film differs from the one it was on before (`lost`, `gained`, `changed`), and every one on none before
   *  (`decided`, or `joined` when another of its cluster's was on one) — each exactly once. */
  private def transitions(before: Map[ListingKey, Option[TmdbId]], after: Map[ListingKey, Option[TmdbId]],
                          clusterOf: Map[ListingKey, Set[ListingKey]]): Seq[String] =
    after.toSeq.flatMap { case (listing, now) =>
      val kind = before.get(listing) match {
        case Some(was) if was == now => None
        case Some(was) => Some(TakeChange(listing, Some(FilmId("film")), was, now).kind)
        case None      => Some(TakeChange(listing, None, None, now,
          placing = if clusterOf.getOrElse(listing, Set.empty).exists(before.contains) then TakeChange.Placing.JoinedPlaced else TakeChange.Placing.NewCluster).kind)
      }
      kind.map(k => s"${k.label} ${ListingKey.serialised(listing)} ${before.get(listing).flatten} -> $now")
    }.sorted

  private def emitted(w: ProjectionWorld): Seq[String] =
    w.takes.toSeq.map(t => s"${t.kind.label} ${ListingKey.serialised(t.listing)} ${t.before} -> ${t.after}").sorted

  /** Every film a world stores as its record, title and year, in no order: what a projection from scratch must store alike.
   *  Less its search title, the first draft's, which the projection still carries (identity-no-drift.md, item 7). */
  private def records(w: ProjectionWorld): Seq[(String, Option[Int], MovieRecord)] =
    w.repository.findAll().map(r => (r.title, r.year, r.record.copy(searchTitle = None)))

  private def shown(film: (String, Option[Int], MovieRecord)): String = {
    val (title, year, record) = film
    s"'$title' $year ${record.copy(data = Map.empty)} data: ${record.data.toSeq.map { case (k, v) => s"$k -> $v" }.sorted.mkString(", ")}"
  }

  /** `declines`: the store refuses some TMDB films' writes for a while — the two worlds then write differently (a patch
   *  where the whole world writes whole), so only each world's change list is held against its own store. `fresh`: no
   *  other writer, no TMDB failure and no emptied venue, and a world from scratch after every tick (the class doc). */
  private def run(seed: Int, ticks: Int, declines: Boolean = false, fresh: Boolean = false): Int =
    new Run(seed, declines, fresh).through(ticks)

  /** One seeded run: the scenario's two worlds fed the same scrapes, decisions, details and outside writes, and held
   *  to each other (or to a projection from scratch) after every tick. Its draws come off one `rng` in the order the
   *  tick takes them. */
  private final class Run(seed: Int, declines: Boolean, fresh: Boolean) {
    private val rng = new Random(seed)
    private val s   = new Scenario(rng)
    s.linked = fresh
    s.fullRows = fresh
    if fresh then s.failing = false
    // Each tick a minute on: a record must not hold when it was first drafted.
    private val ticking = new _root_.tools.MutableClock(clock.instant())
    private var scoped = world(s, IdentityProjection.ScopedBetweenWhole, ticking)
    private var whole  = world(s, 0, ticking)
    // The whole world reads each venue's rows in another order: what a projection makes of a venue's programme is a
    // function of the rows it prints, never of the order it prints them in.
    private val order = new Random(seed * 7919L)
    private var declined = 0

    private def scrape(cinemas: Iterable[Cinema]): Unit = {
      val programmes = cinemas.map(c => c -> s.programme.getOrElse(c, Vector.empty)).toMap
      scoped.scrape(programmes); whole.scrape(programmes.map { case (c, rows) => c -> order.shuffle(rows) })
    }

    /** The ticks run, the number of them in which a store declined a write. */
    def through(ticks: Int): Int = {
      venues.foreach(c => s.programme(c) = Vector.fill(1 + rng.nextInt(4))(s.listing(c)))
      scrape(venues)
      (1 to ticks).foreach(tick)
      declined
    }

    private def tick(t: Int): Unit = {
      s.tick = t
      ticking.advanceSeconds(60)
      val touched = scala.collection.mutable.Set.empty[Cinema]
      val events  = scala.collection.mutable.ListBuffer.empty[String]
      (0 until 1 + rng.nextInt(3)).foreach(_ => edit(t, touched, events))
      scrape(touched)
      scoped.announced.clear(); whole.announced.clear()
      scoped.takes.clear(); whole.takes.clear()
      val (scopedBefore, wholeBefore) = (placed(scoped, s)._1, placed(whole, s)._1)
      val (a, b) = projectBoth(t)
      if a.declined > 0 || b.declined > 0 then declined += 1
      withClue(s"seed $seed, tick $t (scoped: ${a.scoped}, refused: ${a.refused}; ${events.mkString(", ")}): ") {
        if !declines then storesAlike(a, b)
        // A refused projection leaves the store as it was, which a projection from scratch has nothing of.
        if fresh && a.refused.isEmpty then asFromScratch()
        // every listing's take transition in the change list exactly once: nothing dropped, nothing doubled — across a
        // declined write retried, a refusal and a restart
        Seq("scoped" -> (scoped, scopedBefore), "whole" -> (whole, wholeBefore)).foreach { case (name, (w, before)) =>
          val (after, clusterOf) = placed(w, s)
          withClue(s"the $name world's change list: ")(emitted(w) shouldBe transitions(before, after, clusterOf))
        }
      }
    }

    /** One edit of the tick: a venue's programme moves, the resolver decides otherwise, another writer writes, or the worker restarts. */
    private def edit(t: Int, touched: scala.collection.mutable.Set[Cinema], events: scala.collection.mutable.ListBuffer[String]): Unit = {
      val cinema = venues(rng.nextInt(venues.size))
      val shown  = s.programme.getOrElse(cinema, Vector.empty)
      val op = rng.nextInt(11)
      events += s"op $op at ${cinema.pillName}"
      op match {
        case 0 | 1 =>
          s.programme(cinema) = shown :+ (if shown.nonEmpty && rng.nextInt(4) == 0 then s.twin(shown(rng.nextInt(shown.size))) else s.listing(cinema))
          touched += cinema
        case 2 if shown.nonEmpty => s.programme(cinema) = shown.patch(rng.nextInt(shown.size), Nil, 1); touched += cinema
        case 3 if shown.nonEmpty =>
          val i = rng.nextInt(shown.size)
          s.programme(cinema) = shown.updated(i, shown(i).copy(showtimes = s.listing(cinema).showtimes)); touched += cinema
        case 4 if shown.nonEmpty =>
          // The resolver moves one listing: into another group (a merge) or a group of its own (a split).
          val key = Listing.of(cinema, shown(rng.nextInt(shown.size)), normalizer).key
          s.groupOf(key) = if rng.nextBoolean() && s.filmOf.nonEmpty then s.filmOf.keys.toSeq.sorted.apply(rng.nextInt(s.filmOf.size)) else s.newGroup()
        case 5 if s.filmOf.nonEmpty =>
          // The resolver matches a group to another film, or to none.
          val g = s.filmOf.keys.toSeq.sorted.apply(rng.nextInt(s.filmOf.size)); s.filmOf(g) = s.pickFilm()
          // ... its take awaiting an answer, or decided (step 6: a film marked provisional while it awaits one)
          s.pending = if rng.nextBoolean() then s.pending + g else s.pending - g
          if s.linked then s.linkOf(g) = s.pickLinks()
        case 6 if !fresh => otherWriterChangesAFilm(t)
        case 9 if !fresh => otherWriterStoresOrDeletesAFilm(cinema, t)
        case 7 if rng.nextInt(3) == 0 => scoped = scoped.restarted; whole = whole.restarted
        case 10 if declines && rng.nextInt(3) == 0 =>
          // The store refuses one TMDB film's writes for a while, or takes them again.
          val film = 1 + rng.nextInt(6)
          s.declining = if s.declining(TmdbId(film)) then s.declining - TmdbId(film) else s.declining + TmdbId(film)
        case 10 if s.linked && s.filmOf.nonEmpty =>
          // The resolver decides a group matched to no film on other answers: another fallback, lean, or gap.
          s.linkOf(s.filmOf.keys.toSeq.sorted.apply(rng.nextInt(s.filmOf.size))) = s.pickLinks()
        case 8 if !fresh && rng.nextInt(4) == 0 => s.programme(cinema) = Vector.empty; touched += cinema
        case _ => ()
      }
    }

    /** Another writer changes a stored film — each change drawn once, so both worlds take the same write: one a whole
     *  projection keeps (a rating, a chain's network slot), or one it puts back (detail pending again, a venue slot's
     *  year or director — which can move a same-title listing to the other film — TMDB's title, TMDB's details gone). */
    private def otherWriterChangesAFilm(t: Int): Unit = {
      val films = scoped.repository.findAll().sortBy(_.id.value)
      if films.nonEmpty then {
        val film   = films(rng.nextInt(films.size))
        val key    = CacheKey.stored(film.title, film.key(normalizer))
        val rating = 5.0 + rng.nextInt(40) / 10.0
        val (other, otherYear, otherDirector) = titles(rng.nextInt(titles.size))
        val change: MovieRecord => MovieRecord = rng.nextInt(6) match {
          case 0 => _.copy(imdbRating = Some(rating))
          case 1 => r => r.copy(data = r.data + (CinemaCityChain -> SourceData(synopsis = Some(s"Network $t"))))
          case 2 => _.copy(rottenTomatoes = Some((rating * 10).toInt))
          case 3 => r => r.copy(data = r.data.map {
            case (venue: CinemaShowing, slot) => venue -> slot.copy(releaseYear = otherYear, director = otherDirector.toSeq)
            case other => other
          })
          case 4 => r => r.copy(data = r.data.updatedWith(Tmdb)(_.map(_.copy(title = Some(other)))))
          case _ => r => r.copy(data = r.data - Tmdb)
        }
        scoped.cache.putIfPresent(key, change); whole.cache.putIfPresent(key, change)
      }
    }

    /** Another writer stores a film of its own — over a listing a projected film holds, or over none — or deletes one. */
    private def otherWriterStoresOrDeletesAFilm(cinema: Cinema, t: Int): Unit = {
      val films = scoped.repository.findAll().sortBy(_.id.value)
      rng.nextInt(3) match {
        case 0 if films.nonEmpty =>
          val gone = films(rng.nextInt(films.size)).id
          scoped.cache.retireProjected(gone, _root_.tools.SpecClock.PinnedInstant); whole.cache.retireProjected(gone, _root_.tools.SpecClock.PinnedInstant)
        case n =>
          val shown = s.programme.getOrElse(cinema, Vector.empty)
          val row   = if n == 1 && shown.nonEmpty then shown(rng.nextInt(shown.size)) else s.listing(cinema)
          val title = row.movie.title
          val stray = MovieRecord(data = Map(normalizer.slotKey(cinema, title) ->
            SourceData(title = Some(title), rawTitle = Some(title), releaseYear = row.movie.releaseYear, director = row.director,
              filmUrl = row.filmUrl, showtimes = row.showtimes)))
          val key = CacheKey(s"$title stray $t", row.movie.releaseYear, normalizer)
          ProjectedRows.write(scoped.cache, key, stray); ProjectedRows.write(whole.cache, key, stray)
      }
    }

    /** The scoped world projects as the model takes its scrapes in about half the time (`tickChanged`), on the period
     *  otherwise — and on the period whenever none has run yet; the whole world on the period. Neither writes a film as it was. */
    private def projectBoth(t: Int): (ProjectionTick, ProjectionTick) = {
      def held(w: ProjectionWorld) = w.repository.findAll().map(r => r.id -> (r.key(normalizer), r.record)).toMap
      val (scopedHeld, wholeHeld) = (held(scoped), held(whole))
      val a = Option.when(rng.nextBoolean())(scoped.projection.tickChanged()).flatten.getOrElse(scoped.projection.tick())
      val b = whole.projection.tick()
      // a film a projection writes is one it moves: its key, or its record as written
      Seq("scoped" -> (a, scopedHeld), "whole" -> (b, wholeHeld)).foreach { case (name, (projected, before)) =>
        withClue(s"seed $seed, tick $t: the $name world wrote films as they were: ")(projected.changed.filter(f => before.get(f.id).exists {
          case (key, record) => key == f.key && models.ShowtimesDigest.leanEqual(record, f.record) }).map(_.id) shouldBe empty)
      }
      (a, b)
    }

    private def storesAlike(a: ProjectionTick, b: ProjectionTick): Unit = {
      a.refused shouldBe b.refused
      val (mine, theirs) = (stored(scoped), stored(whole))
      if mine.diff(theirs).nonEmpty || theirs.diff(mine).nonEmpty then fail(s"the stores differ —\n  scoped only: ${mine.diff(theirs).map(render).mkString("\n    ")}\n  whole only: " +
        theirs.diff(mine).map(render).mkString("\n    "))
      scoped.filmIds.allChecked().required.sortBy(_.counter) shouldBe whole.filmIds.allChecked().required.sortBy(_.counter)
      scoped.announced.map(_.toString).sorted shouldBe whole.announced.map(_.toString).sorted
      scoped.reported shouldBe whole.reported   // the films they report
      if a.refused.isEmpty then indexAsBuilt(scoped, s)
      whole.drifts.filter(_ != 0) shouldBe empty
      scoped.drifts.filter(_ != 0) shouldBe empty
    }

    private def asFromScratch(): Unit = {
      val anew = world(s, 0, ticking)
      anew.scrape(scoped.intake.rowsOf(venues.toSet))
      anew.projection.tick()
      val (mine, theirs) = (records(scoped), records(anew))
      if mine.diff(theirs).nonEmpty || theirs.diff(mine).nonEmpty then fail(s"the records differ from a projection from scratch —\n  incremental only: " +
        mine.diff(theirs).map(shown).mkString("\n    ") + "\n  from scratch only: " + theirs.diff(mine).map(shown).mkString("\n    "))
    }
  }

  /** `run` over every seed, the seeds side by side: each builds its own worlds and shares nothing with another. One
   *  after another, the 750 seeds of the three tests below were the worker's longest suite (474 s on CI, 2026-10-27). */
  private def seeds(of: Range)(run: Int => Int): Seq[Int] = {
    SpecPool.usingContext(Runtime.getRuntime.availableProcessors) { ec =>
      scripts.ParallelTasks.all(of)(run)(using ec)
    }
  }

  "A projection of what moved" should "store, tick after tick, exactly what a projection of the whole corpus stores" in {
    seeds(1 to 400)(seed => run(seed, ticks = 24))
  }

  it should "store, tick after tick, exactly the records a projection from scratch over the same inputs stores" in {
    seeds(1 to 150)(seed => run(seed, ticks = 24, fresh = true))
  }

  // Every listing's take transition is in the change list exactly once — what the staging screen and the take-change
  // counter read — through writes the store refuses (the film parked, retried), refusals and restarts.
  it should "emit each take the store moved exactly once, writes it refused and restarts included" in {
    seeds(1 to 200)(seed => run(seed, ticks = 24, declines = true)).sum should be > 20   // refusals really happened
  }

  // Two unmatched films of one title and year, the older under the plain key: another writer deletes it as its venue
  // drops the listing — nothing now leads to the younger film but the key the deleted one held.
  it should "give a key a deleted film held to the film waiting for it, though nothing else of either moved" in {
    val s = new Scenario(new Random(1))
    s.failing = false
    val older   = CinemaMovie(Movie("Obcy", releaseYear = Some(1979)), Rialto, None, None, None, Nil, Nil, Seq(Showtime(start, None)))
    val younger = older.copy(cinema = KinoMuza)
    s.programme(Rialto) = Vector(older)
    val (scoped, whole) = (world(s, IdentityProjection.ScopedBetweenWhole), world(s, 0))
    def both[A](f: ProjectionWorld => A): (A, A) = (f(scoped), f(whole))
    both(_.scrape(Map(Rialto -> Vector(older))))
    both(_.projection.tick())
    // Its own group, so the younger stays a film of its own under the variant key.
    s.groupOf(Listing.of(KinoMuza, younger, normalizer).key) = s.newGroup()
    s.filmOf(s.groupOf(Listing.of(KinoMuza, younger, normalizer).key)) = None
    s.programme(KinoMuza) = Vector(younger)
    both(_.scrape(Map(KinoMuza -> Vector(younger))))
    both(_.projection.tick())
    both(_.projection.tick())
    scoped.repository.findAll().map(_.key(normalizer)).sorted should have size 2
    val holder = scoped.repository.findAll().find(_.key(normalizer) == "obcy|1979").get.id
    // The venue drops the older film for another (an empty scrape would be held by the scrape guard).
    val instead = older.copy(movie = Movie("Diuna", releaseYear = Some(2021)))
    s.programme(Rialto) = Vector(instead)
    both(w => { w.cache.retireProjected(holder, _root_.tools.SpecClock.PinnedInstant); w.scrape(Map(Rialto -> Vector(instead))) })
    val (a, _) = both(_.projection.tick())
    thePoint {
      a.scoped shouldBe true
      stored(scoped) shouldBe stored(whole)
      scoped.repository.findAll().filter(_.title == "Obcy").map(_.key(normalizer)) shouldBe Seq("obcy|1979")
    }
  }

  // Prod PL 2026-10-27: every hourly projection of the whole corpus rewrote a few films as they were — none of their
  // documents moved — and counted each as drift, "(key)", which read as a key flipping: a venue slot the memo held that a
  // build from its rows did not give, built in full before the write and found to be the one stored.
  it should "write, and count as drift, no film whose slots built in full are the ones it holds" in {
    val s = new Scenario(new Random(11))
    s.failing = false
    var stale = false
    val w = world(s, IdentityProjection.ScopedBetweenWhole, memo = environment => new VenueSlotMemo(environment) {
      override private[identity] def lookup(key: VenueSlotMemo.Key, stored: => Option[Seq[(Source, SourceData)]]) =
        super.lookup(key, stored).map(lean => if !stale then lean else lean.map { case (source, slot) => source -> slot.copy(synopsis = Some("held")) })
    })
    venues.foreach(c => s.programme(c) = Vector.fill(2)(s.listing(c)))
    w.scrape(s.programme.toMap)
    w.projection.tickWhole()
    w.projection.tickWhole()
    val held = stored(w)
    stale = true
    val reconcile = w.projection.tickWhole()
    (reconcile.changed.map(_.id), w.drifts.toSeq) shouldBe ((Nil, Seq(0, 0)))
    stored(w) shouldBe held
  }

  // Prod 2026-10-26 (PL): a venue page read again moves the slot its listing builds (`VenueSlots.VenueRows.pages`), with
  // nothing of the listing moved — Kino KDK's films, their pages re-read after each hourly scrape. Only the hourly
  // projection of the whole corpus rebuilt those slots, and counted every one as drift.
  // The feed may have dropped the filings since the projection last asked (`IndexedVenuePageFacts.takeMoved` None): every
  // listing on a page is then a change.
  Seq[(String, Seq[(Cinema, String)] => Option[Seq[(Cinema, String)]])](
    "named on the feed" -> (Some(_)), "the feed no longer holding its filing" -> (_ => None)).foreach { case (told, tell) =>
    it should s"project a listing whose venue page moved, though nothing else of it did: $told" in {
      val s = new Scenario(new Random(1))
      s.failing = false
      val page = "https://rialto/lalka-2026"
      val row  = CinemaMovie(Movie("Lalka", releaseYear = Some(2026)), Rialto, None, Some(page), None, Nil, Nil, Seq(Showtime(start, None)))
      s.programme(Rialto) = Vector(row)
      var synopsis = "Pierwsza wersja"
      val facts: VenuePageFacts = (cinema, p) => Option.when(cinema == Rialto && p == page)(SourceData(synopsis = Some(synopsis)))
      // Each world is told of a page that moved once, as the page index tells the projection.
      val unread = scala.collection.mutable.Map.empty[Int, Seq[(Cinema, String)]].withDefaultValue(Nil)
      def pageWorld(between: Int) = new ProjectionWorld(new InMemoryMovieRepository(
        screenings = Some(new services.movies.InMemoryScreeningsRepository()),
        slots = Some(new services.movies.InMemorySlotsRepository()), normalizer = normalizer), venues, clock,
        s.resolve, s.details, scopedBetweenWhole = between, pages = facts,
        pagesMoved = () => { val taken = unread(between); unread(between) = Nil; if taken.isEmpty then Some(Nil) else tell(taken) })
      val (scoped, whole) = (pageWorld(IdentityProjection.ScopedBetweenWhole), pageWorld(0))
      def both[A](f: ProjectionWorld => A): (A, A) = (f(scoped), f(whole))
      both(_.scrape(Map(Rialto -> Vector(row))))
      both(_.projection.tick())
      both(_.projection.tick())
      synopsis = "Druga wersja"
      Seq(IdentityProjection.ScopedBetweenWhole, 0).foreach(w => unread(w) = Seq(Rialto -> page))
      val (a, _) = both(_.projection.tick())
      a.scoped shouldBe true
      stored(scoped) shouldBe stored(whole)
      scoped.repository.findAll().flatMap(_.record.data.collect { case (_: CinemaShowing, slot) => slot.synopsis }) shouldBe Seq(Some("Druga wersja"))
      whole.drifts.filter(_ != 0) shouldBe empty
    }
  }

  it should "project only the films its changes reach, not the whole corpus" in {
    val s = new Scenario(new Random(7))
    s.failing = false
    val w = world(s, IdentityProjection.ScopedBetweenWhole)
    venues.foreach(c => s.programme(c) = Vector.fill(4)(s.listing(c)))
    w.scrape(s.programme.toMap)
    w.projection.tick().scoped shouldBe false
    w.projection.tick()
    val idle = w.projection.tick()
    idle.scoped shouldBe true
    idle.wroteNothing shouldBe true
    idle.slotsReused + idle.slotsBuilt shouldBe 0   // nothing moved: no film drafted
    s.programme(Rialto) = s.programme(Rialto) :+ s.listing(Rialto)
    w.scrape(Map(Rialto -> s.programme(Rialto)))
    val moved = w.projection.tick()
    thePoint {
      moved.scoped shouldBe true
      (moved.slotsReused + moved.slotsBuilt) should be < w.repository.findAll().map(_.record.cinemaSlotCount).sum
    }
  }

  it should "project the whole corpus again after every ScopedBetweenWhole scoped projections" in {
    val (_, w) = scrapedTwoEach(3, 2)
    (1 to 7).map(_ => w.projection.tick().scoped) shouldBe Seq(false, true, true, false, true, true, false)
    w.drifts shouldBe Seq(0, 0)
    w.reconciles shouldBe Seq(true, true)   // the first, with nothing before it, is the boot's, not a reconcile
  }

  it should "project on scrapes once the boot's projection ran, and count that one as no reconcile" in {
    // The boot path (IdentityProjectionWiring.bootProjectionTick) is projectQuietly: through tick(), which lets every projection
    // the model's scrapes ask for run — any other way in, and each would wait for the first forever (9b8d0aacc's outage).
    val (_, w) = scrapedTwoEach(9, IdentityProjection.ScopedBetweenWhole)
    w.projection.tickChanged() shouldBe empty        // nothing before the boot's
    w.projection.projectQuietly() shouldBe true
    w.projection.tickChanged() shouldBe defined
    w.reconciles shouldBe empty
  }

  it should "count an hourly reconcile with no projection before it as unmeasured, and measure the next one's drift" in {
    // Prod 2026-10-04: every worker restarted within the hour, and its only whole projection was the boot's first —
    // no projection before it, so no scope to check: drift was never measured, and no series said so.
    val (_, w) = scrapedTwoEach(5, IdentityProjection.ScopedBetweenWhole)
    w.projection.tickWhole()
    (w.reconciles.toSeq, w.drifts.toSeq) shouldBe ((Seq(false), Nil))
    w.projection.tickWhole()
    thePoint {
      (w.reconciles.toSeq, w.drifts.toSeq) shouldBe ((Seq(false, true), Seq(0)))
    }
  }

  it should "project as the model takes the scrapes in only once the period has projected, and never count toward the reconcile" in {
    // A worker's first projection is of the whole corpus, on the period after boot; one run on scrapes waits for it. Run
    // on scrapes, a projection reads only the venues the intake took (no stamps), records no slot fingerprints, and leaves
    // the hour between two whole projections to be counted by the periodic ones.
    val (s, w) = scrapedTwoEach(3, 2)
    w.projection.tickChanged() shouldBe None
    w.projection.tick().scoped shouldBe false
    val recorded = w.fingerprints.all()
    thePoint {
      (1 to 3).foreach { i =>
        s.programme(Rialto) = s.programme(Rialto) :+ s.listing(Rialto)
        w.scrape(Map(Rialto -> s.programme(Rialto)))
        val changed = w.projection.tickChanged().get
        withClue(s"run $i: ")(changed.scoped shouldBe true)
      }
      w.fingerprints.all() shouldBe recorded
      (1 to 3).map(_ => w.projection.tick().scoped) shouldBe Seq(true, true, false)
      w.drifts shouldBe Seq(0)
    }
  }

  it should "not count a projection settled while a written film lacks its TMDB details, nor one that failed" in {
    // No period comes back for them: the trigger tries an unsettled projection again (`EventTrigger.retry`).
    val s = new Scenario(new Random(3))
    var broken = false
    val w = new ProjectionWorld(new InMemoryMovieRepository(screenings = Some(new services.movies.InMemoryScreeningsRepository()),
      slots = Some(new services.movies.InMemorySlotsRepository()), normalizer = normalizer), venues, clock,
      read => if broken then throw new IllegalStateException("model down") else s.resolve(read), details = (_, _) => None)
    venues.foreach(c => s.programme(c) = Vector.fill(3)(s.listing(c)))
    w.scrape(s.programme.toMap)
    val first = w.projection.tick()
    first.changed.exists(_.record.tmdbId.isDefined) shouldBe true
    w.projection.settled(first) shouldBe false
    broken = true
    w.projection.tickChangedQuietly() shouldBe false
    broken = false
    // With nothing written to build on, the next projection on scrapes reads and projects the whole corpus.
    thePoint {
      w.projection.tickChanged().map(_.scoped) shouldBe Some(false)
      w.projection.tickChanged().map(_.scoped) shouldBe Some(true)
    }
  }
}

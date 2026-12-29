package services.identity

import models.{FilmId, ImdbId, StoredMovieRecord, StringPool, TmdbId, WikidataId}

import tools.SpecClock.given

import models.{Cinema, CinemaMovie, CinemaShowing, Country, Filmweb, Helios, Imdb, KinoApollo, KinoMuza, Movie, MovieRecord, Multikino, Rialto, Showtime, SourceData, Tmdb, ListingKey}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.{CinemaSlotBuilder, ScreeningTokens, SingleCountryNormalizer, VenuePageFacts}
import java.time.{Instant, LocalDateTime}
import services.identity.measures.{DecisionTrace, Listing, Resolution, ResolverDecision}
import ratchets.testsupport.ThePoint.thePoint

/**
 * The identity projection's pure decisions over hand-built decisions: which film keeps which id,
 * what each film's record holds, and that a second projection over the first's output writes
 * nothing. The resolver itself is exercised elsewhere; here its decisions are given, so each case
 * pins exactly one rule of the plan.
 */
class IdentityProjectionPlanSpec extends AnyFlatSpec with Matchers {

  private val normalizer = SingleCountryNormalizer.titleNormalizer
  private val slots      = new CinemaSlotBuilder(Country.Poland.language, new StringPool)
  private val tokens     = ScreeningTokens.of(Country.Poland)

  /** The drafts of every film of the corpus: its index built afresh ([[ProjectionIndexing.index]]), the whole of it drafted. */
  private def draftWhole(listings: Seq[ProjectedListing], resolution: Resolution, stored: Seq[StoredMovieRecord],
                         counters: FilmIdCounters, normalizer: services.titles.TitleNormalizer, slots: CinemaSlotBuilder,
                         tokens: ScreeningTokens, rowsOf: Set[Cinema] => Map[Cinema, Seq[CinemaMovie]],
                         memo: VenueSlotMemo = VenueSlotMemo.none, pages: VenuePageFacts = VenuePageFacts.none): ProjectionDraft = {
    val whole = ProjectionIndexing.index(listings, resolution, stored, counters, normalizer)
    IdentityProjectionPlan.draftOf(whole, whole.everything, normalizer, new VenueSlots.FromArchive(normalizer, slots, tokens, rowsOf, pages), memo)
  }
  private val start      = LocalDateTime.of(2026, 9, 27, 18, 0)

  private def row(cinema: Cinema, title: String, year: Option[Int] = None, director: Option[String] = None,
                  page: Option[String] = None, hours: Seq[Int] = Seq(0, 24)): ProjectedListing = {
    val cm = CinemaMovie(Movie(title, releaseYear = year), cinema, None, page, None, Nil, director.toSeq,
      hours.map(h => Showtime(start.plusHours(h.toLong), None)))
    val listing = ProjectedListing.of(Listing.of(cinema, cm, normalizer), cm)
    full(listing) = cm
    listing
  }

  // Each listing's row as published, showtimes and all: what the projection reads a venue's rows back as (`rowsOf`).
  private val full = scala.collection.mutable.Map.empty[ProjectedListing, CinemaMovie]
  private def rowsOf(listings: Seq[ProjectedListing]): Set[Cinema] => Map[Cinema, Seq[CinemaMovie]] =
    venues => listings.filter(l => venues(l.listing.cinema)).groupMap(_.listing.cinema)(full)

  /** The slot a stored film holds for `l`, as the landing wrote it. */
  private def slotOf(l: ProjectedListing): (models.Source, SourceData) =
    normalizer.slotKey(l.listing.cinema, l.listing.cleanTitle) ->
      SourceData(title = Some(l.listing.cleanTitle), rawTitle = Some(l.listing.rawTitle), releaseYear = l.listing.year,
        director = l.listing.directors, filmUrl = l.listing.page)

  private def decision(film: Option[Int], members: ProjectedListing*): ResolverDecision =
    ResolverDecision(members.map(_.listing.key).sorted, film.map(TmdbId(_)), 0.9,
      if film.isDefined then ResolverDecision.Basis.OwnMatch else ResolverDecision.Basis.NoCandidate, Nil)()

  private def resolution(decisions: ResolverDecision*): Resolution = {
    val ds = decisions.sortBy(_.members.head)(using ListingKey.ordering)
    Resolution(ds, ds.size, ds.zipWithIndex.flatMap { case (d, i) => d.members.map(_ -> i) }.toMap, Nil, Nil, 0, 0, 0, 0, 0, Map.empty)
  }

  /** A film's TMDB details, as the projection's details fetch would add them. */
  private def detailed(film: ProjectedFilm, title: String, year: Int): ProjectedFilm =
    film.copy(record = film.record.copy(data = film.record.data + (Tmdb -> SourceData(title = Some(title), releaseYear = Some(year)))))

  private def plan(listings: Seq[ProjectedListing], r: Resolution, stored: Seq[StoredMovieRecord] = Nil,
                   counters: FilmIdCounters = FilmIdCounters.empty, pages: VenuePageFacts = VenuePageFacts.none): ProjectionPlan = {
    val d = draftWhole(listings, r, stored, counters, normalizer, slots, tokens, rowsOf(listings), pages = pages)
    val p = FilmKeys.finish(d, normalizer, id => stored.exists(_.id == id))
    p.copy(films = FullVenueSlots.complete(p.films, d, id => stored.find(_.id == id).map(_.record),
      ProjectionIndexing.index(listings, r, stored, counters, normalizer), new VenueSlots.FromArchive(normalizer, slots, tokens, rowsOf(listings), pages)))
  }

  private def storedOf(p: ProjectionPlan): Seq[StoredMovieRecord] =
    p.films.map(f => StoredMovieRecord(f.title, f.year, f.record, f.id, Some(f.key)))

  private def counters(p: ProjectionPlan): FilmIdCounters = FilmIdCounters.of(p.counterAdditions).toOption.get

  private val lalka = Seq(row(Multikino, "Lalka", Some(2026), Some("Maciej Kawalski")), row(Helios, "Lalka", Some(2026)),
    row(KinoApollo, "Lalka 2D PL", page = Some("https://apollo/lalka")))
  private val obcy  = Seq(row(Rialto, "Obcy", Some(1979)), row(KinoMuza, "Obcy", Some(1979), hours = Seq(3)))

  "A first projection" should "make one film per cluster, each under its own key, keeping every listing's showtimes" in {
    val p = plan(lalka ++ obcy, resolution(decision(Some(1), lalka*), decision(None, obcy*)))
    p.films.map(_.members.toSet) should contain theSameElementsAs Seq(lalka.map(_.listing.key).toSet, obcy.map(_.listing.key).toSet)
    p.films.map(_.key).distinct.size shouldBe 2
    p.retired shouldBe empty
    p.regroupings shouldBe Regroupings(0, 0, 0, 2, 0)
    p.counterAdditions.map(_.counter).sorted shouldBe Seq(1L, 2L)
    val (matched, none) = p.films.partition(_.record.tmdbId.isDefined)
    thePoint {
      matched.head.record.tmdbId shouldBe Some(TmdbId(1))
      none.head.record.tmdbAttempt.map(_.evidence) shouldBe Some(FilmRecordDrafts.ResolverVerdict)
      none.head.record.readyToProject shouldBe true
      // P4: every listing's showtimes are on its film, at its venue.
      (lalka ++ obcy).foreach { l =>
        val film = p.films.find(_.members.contains(l.listing.key)).get
        val atVenue = film.record.data.collect { case (CinemaShowing(c, _), sd) if c == l.listing.cinema => sd.showtimes }.flatten
        atVenue.map(_.dateTime) should contain allElementsOf full(l).showtimes.map(_.dateTime)
      }
    }
  }

  "A listing whose title bills its director" should "keep its showtimes on its film, though the credit is not in the row" in {
    // Record runs 408 (PL, "… reż. Andrzej Wajda" at Kino Sokolnia Kępno) and 469 (DE, "Alpha (dir. Ducournau)"): the
    // listing's key read the credit off its title, the venue's rows were keyed without it, so the film was drafted
    // with no slot at the venue -- "held by NO stored film", and a card with no screening.
    val wajda = row(KinoMuza, "Bez znieczulenia (1985) reż. Andrzej Wajda", hours = Seq(5))
    wajda.listing.directors shouldBe Seq("Andrzej Wajda")
    val p = plan(Seq(wajda), resolution(decision(None, wajda)))
    val film = p.films.find(_.members.contains(wajda.listing.key)).get
    val atVenue = film.record.data.collect { case (CinemaShowing(c, _), sd) if c == KinoMuza => sd.showtimes }.flatten
    thePoint {
      atVenue.map(_.dateTime) shouldBe full(wajda).showtimes.map(_.dateTime)
    }
  }

  "The films a first projection wrote" should "project to themselves: a second projection changes no id, key or record" in {
    val r     = resolution(decision(Some(1), lalka*), decision(None, obcy*))
    val first = plan(lalka ++ obcy, r)
    val withDetails = first.copy(films = first.films.map(f => if f.record.tmdbId.isDefined then detailed(f, "Lalka", 2026) else f))
    val second = plan(lalka.reverse ++ obcy, r, storedOf(withDetails), counters(first))
    second.films.map(f => (f.id, f.key, f.record)) should contain theSameElementsAs withDetails.films.map(f => (f.id, f.key, f.record))
    second.regroupings.isEmpty shouldBe true
    Seq(Regroupings(1, 0, 0, 0, 0), Regroupings(0, 1, 0, 0, 0), Regroupings(0, 0, 1, 0, 0), Regroupings(0, 0, 0, 1, 0), Regroupings(0, 0, 0, 0, 1)).map(_.isEmpty) shouldBe Seq.fill(5)(false)
    second.counterAdditions shouldBe empty
  }

  // Prod PL 2026-11-11/12, Kino Luna "Narodzenie Króla. Zero A.D. | spotkanie …": a film retired by overlap and drafted
  // again under its first key minted the very id it had (a digest of that key), which the map still holds under its old
  // counter — so the store refused the entry ("identity_film_ids: 1 entr(ies) refused as already mapped", 632 lines in
  // 14 days, every country) and the film's id was back on a counter the plan never gave it.
  "A film drafted again after its film was retired" should "get an id the FilmId map has never held, its entry stored" in {
    val r     = resolution(decision(None, obcy*))
    val first = plan(obcy, r)
    val map   = counters(first)
    // retired: no stored film holds the id any more, the map keeps it for good
    val again = plan(obcy, r, stored = Nil, counters = map)
    again.films.map(_.id).filter(id => map.counterOf(FilmId(id.value)).isDefined) shouldBe empty
    val store = new InMemoryFilmIdCounterStore
    thePoint {
      store.insert(map.entries) shouldBe map.size
      store.insert(again.counterAdditions) shouldBe again.counterAdditions.size
    }
  }

  // The stored record's map is kept wherever a slot drafted is the very one it holds (the cache keeps the projection's lean
  // slots): drafted anew, a wide film's map of thousands of slots was a copy each projection, kept until the next write —
  // promoted to the old generation and left to die there.
  "A film drafted again over its own lean slots" should "be drafted over the stored record's very map" in {
    val r      = resolution(decision(Some(1), lalka*), decision(None, obcy*))
    val memo   = new VenueSlotMemo(0L)
    val first  = draftWhole(lalka ++ obcy, r, Nil, FilmIdCounters.empty, normalizer, slots, tokens, rowsOf(lalka ++ obcy), memo)
    memo.endTick()
    val firstPlan = FilmKeys.finish(first, normalizer, _ => false)
    val stored = firstPlan.films.map(f => StoredMovieRecord(f.title, f.year, f.record, f.id, Some(f.key)))
    val again  = draftWhole(lalka ++ obcy, r, stored, counters(firstPlan), normalizer, slots, tokens, rowsOf(lalka ++ obcy), memo)
    val byId   = stored.map(s => s.id -> s.record).toMap
    again.drafts.size shouldBe 2
    again.drafts.foreach(d => assert(d.record.data eq byId(d.inherited.get).data, s"${d.inherited}: the stored map was copied"))
  }

  // A restarted worker's memo holds nothing, only the fingerprints the last run recorded (VenueSlotMemo.seed): each venue's
  // slots are then the ones the listings' stored film holds there (LeanVenueSlots.storedAt), reused when they fingerprint
  // as built from the very rows, priors and pages the venue has now -- no venue built again.
  "A restarted worker's first draft" should "reuse every venue's slots its stored film holds, building none" in {
    val r      = resolution(decision(Some(1), lalka*), decision(None, obcy*))
    val ran    = new VenueSlotMemo(0L)
    val first  = draftWhole(lalka ++ obcy, r, Nil, FilmIdCounters.empty, normalizer, slots, tokens, rowsOf(lalka ++ obcy), ran)
    ran.endTick() shouldBe ((0, 5))
    val firstPlan = FilmKeys.finish(first, normalizer, _ => false)
    val restarted = new VenueSlotMemo(0L)
    restarted.seed(ran.fingerprints)
    draftWhole(lalka ++ obcy, r, storedOf(firstPlan), counters(firstPlan), normalizer, slots, tokens, rowsOf(lalka ++ obcy), restarted)
    thePoint { restarted.endTick() shouldBe ((5, 0)) }
  }

  "A film drafted again whole with the listings it had" should "keep the shape's keys it held, not a sorted copy" in {
    val r      = resolution(decision(Some(1), lalka*), decision(None, obcy*))
    val memo   = new VenueSlotMemo(0L)
    val shapes = FilmShapes()
    def drafted(stored: Seq[StoredMovieRecord], counters: FilmIdCounters) = {
      val index = ProjectionIndexing.index(lalka ++ obcy, r, stored, counters, normalizer)
      val d = IdentityProjectionPlan.draftOf(index, index.everything, normalizer,
        new VenueSlots.FromArchive(normalizer, slots, tokens, rowsOf(lalka ++ obcy)), memo, shapes)
      memo.endTick(); shapes.commit(ProjectionScope.Whole); d
    }
    val first     = drafted(Nil, FilmIdCounters.empty)
    val firstPlan = FilmKeys.finish(first, normalizer, _ => false)
    val held      = first.drafts.map(d => d.counter -> shapes.get(d.counter).get.keys).toMap
    val stored    = firstPlan.films.map(f => StoredMovieRecord(f.title, f.year, f.record, f.id, Some(f.key)))
    drafted(stored, counters(firstPlan)).drafts.foreach(d => assert(shapes.get(d.counter).get.keys eq held(d.counter), s"${d.counter}: keys copied"))
  }

  "A stored film" should "keep its legacy id, its ratings and its TMDB slot when the resolver keeps its listings on the same film" in {
    val legacy = StoredMovieRecord("Lalka", Some(2026), MovieRecord(tmdbId = Some(TmdbId(1)), imdbRating = Some(7.1),
      data = Map(Tmdb -> SourceData(title = Some("Lalka")), slotOf(lalka.head))),
      FilmId("lalka|2026"), Some("lalka|2026"))
    val p = plan(lalka, resolution(decision(Some(1), lalka*)), Seq(legacy))
    p.films.map(_.id) shouldBe Seq(FilmId("lalka|2026"))
    p.films.head.record.imdbRating shouldBe Some(7.1)
    p.films.head.record.data.keySet should contain(Tmdb)
    p.regroupings shouldBe Regroupings(0, 0, 0, 0, 0)
    p.counterAdditions shouldBe Seq(FilmIdCounter(FilmId("lalka|2026"), 1))
  }

  it should "lose the old film's ratings and details when the resolver names another film" in {
    val stored = StoredMovieRecord("Lalka", Some(1968), MovieRecord(tmdbId = Some(TmdbId(2)), imdbRating = Some(8.0),
      data = Map(Tmdb -> SourceData(title = Some("Lalka")), slotOf(lalka.head))),
      FilmId("lalka|1968"), Some("lalka|1968"))
    val d = draftWhole(lalka, resolution(decision(Some(1), lalka*)), Seq(stored), FilmIdCounters.empty,
      normalizer, slots, tokens, rowsOf(lalka))
    d.drafts.map(_.inherited) shouldBe Seq(Some(FilmId("lalka|1968")))
    d.drafts.head.record.imdbRating shouldBe None
    d.drafts.head.needsDetails shouldBe Some(TmdbId(1))
  }

  /** "Łowca androidów: Final Cut" leans to Ridley Scott's 2026 film, below every rule's cut: a lean is no link, so its
   *  card links no IMDb id — not the lean's, and not one its stored record held for it ("Tatarak" held Wajda's 2009 film's,
   *  "Lalka" (2026) the 1968 film's), which is no input. A fallback IMDb film the resolver took links that film, unrated
   *  unless it is the one held, a gap included. */
  it should "link an unmatched film by its fallback alone, never by the film its listings lean to" in {
    val carried = StoredMovieRecord("Obcy", Some(1979), MovieRecord(imdbId = Some(ImdbId("tt1360887")), imdbRating = Some(6.3),
      searchTitle = Some("Obcy"), data = Map(slotOf(obcy.head))), FilmId("obcy|1979"), Some("obcy|1979"))
    def leaning(imdbNumber: Int) = decision(None, obcy*).copy(leaning = Some(ResolverDecision.Leaning(TmdbId(51010), imdbNumber)))(DecisionTrace.Empty)
    def fallback(id: String) = decision(None, obcy*).copy(fallback = Some(ResolverDecision.Fallback("imdb", id, 0.4)))(DecisionTrace.Empty)
    def drafted(d: ResolverDecision, stored: Seq[StoredMovieRecord] = Seq(carried)) =
      draftWhole(obcy, resolution(d), stored, FilmIdCounters.empty, normalizer, slots, tokens, rowsOf(obcy)).drafts.head.record
    val lean = drafted(leaning(1360887))
    (lean.imdbId, lean.imdbRating) shouldBe ((None, None))
    drafted(leaning(1360887), stored = Nil).imdbId shouldBe None
    val kept = drafted(fallback("tt1360887"))
    (kept.imdbId, kept.imdbRating) shouldBe ((Some(ImdbId("tt1360887")), Some(6.3)))
    val other = drafted(fallback("tt0064570"))
    (other.imdbId, other.imdbRating) shouldBe ((Some(ImdbId("tt0064570")), None))
    drafted(fallback("tt0064570").copy(unanswered = 1)(DecisionTrace.Empty)).imdbId shouldBe Some(ImdbId("tt0064570"))
    val gap = drafted(decision(None, obcy*).copy(unanswered = 1)(DecisionTrace.Empty))
    thePoint {
      (gap.imdbId, gap.imdbRating) shouldBe ((None, None))
    }
  }

  /** What only an earlier projection wrote — a no-match stamped when first reached (or by the pipeline before), the
   *  synopses a venue gone printed, the IMDb id and Wikidata item an earlier decision linked — is no input: a film is
   *  drafted over its stored record exactly as from scratch. A matched film's IMDb id and Wikidata item are TMDB's
   *  details', another writer's, so it holds none here. The search title its first listings read is the one field still
   *  carried (item 7's open part), so both sides drop it. */
  it should "be drafted over its stored record exactly as over none, matched or not, answered or not" in {
    val written = MovieRecord(searchTitle = Some("Obcy 8 pasazer Nostromo"), imdbId = Some(ImdbId("tt0078748")), wikidataId = Some(WikidataId("Q103569")),
      tmdbAttempt = Some(models.TmdbAttempt(FilmRecordDrafts.ResolverVerdict, Instant.parse("2026-09-01T00:00:00Z"))),
      retainedSynopses = Map(normalizer.slotKey(Helios, "Obcy") -> "Statek Nostromo."), data = Map(slotOf(obcy.head)))
    val decisions = Seq(decision(None, obcy*), decision(None, obcy*).copy(unanswered = 1)(DecisionTrace.Empty), decision(Some(348), obcy*),
      decision(None, obcy*).copy(fallback = Some(ResolverDecision.Fallback("wikidata", "Q141180912", 1.0)))(DecisionTrace.Empty))
    decisions.foreach { d =>
      val record = if d.film.isEmpty then written else written.copy(tmdbId = d.film, imdbId = None, wikidataId = None)
      val stored = StoredMovieRecord("Obcy", Some(1979), record, FilmId("obcy|1979"), Some("obcy|1979"))
      def drafted(stored: Seq[StoredMovieRecord]) =
        draftWhole(obcy, resolution(d), stored, FilmIdCounters.empty, normalizer, slots, tokens, rowsOf(obcy)).drafts.head.record
      withClue(s"$d: ")(drafted(Seq(stored)).copy(searchTitle = None) shouldBe drafted(Nil).copy(searchTitle = None))
    }
  }

  it should "keep an unmatched film's record as it is when the resolver matched it to no film before" in {
    val first  = plan(obcy, resolution(decision(None, obcy*)))
    val second = plan(obcy, resolution(decision(None, obcy*)), storedOf(first), counters(first))
    second.films.map(_.record) shouldBe first.films.map(_.record)
  }

  /** A chain's venue pages land on its network slot (`CinemaCityChain`), which no listing is
   *  published at: venue source data, not the matched film's, so it stays whatever the match. Dropped,
   *  a cut-over country lost every Cinema City page's detail at its next projection (Identity model
   *  convergence, run 36756016590: 1,163 of Poland's readable pages unanswered). */
  it should "keep its chain network's detail slot, whether the resolver keeps its film or names another" in {
    val network = models.CinemaCityChain -> SourceData(synopsis = Some("Wokulski."), director = Seq("Maciej Kawalski"))
    Seq(Some(1), Some(2)).foreach { film =>
      val stored = StoredMovieRecord("Lalka", Some(2026), MovieRecord(tmdbId = Some(TmdbId(1)), data = Map(slotOf(lalka.head), network)),
        FilmId("lalka|2026"), Some("lalka|2026"))
      val d = draftWhole(lalka, resolution(decision(film, lalka*)), Seq(stored), FilmIdCounters.empty,
        normalizer, slots, tokens, rowsOf(lalka))
      withClue(s"resolved to $film: ")(d.drafts.head.record.data.get(models.CinemaCityChain) shouldBe Some(network._2))
    }
  }

  /** A venue page's year, written onto the slot by the detail enrichment, is the listing's: a
   *  projection that rebuilds the slot from a yearless listing keeps it, as the landing does. Dropped,
   *  the model read the page again without it and un-decided its own match (Identity model
   *  convergence, run 36782873474: Nowe Horyzonty's 'Bunkier' went 2021, then no match, then 2021). */
  it should "keep the year its venue page gave a yearless listing's slot, whatever film the resolver names" in {
    val bunkier  = row(KinoMuza, "Bunkier", page = Some("https://kinomuza.pl/film/bunkier"))
    val enriched = slotOf(bunkier) match { case (source, slot) => source -> slot.copy(releaseYear = Some(2021), director = Seq("Jenny Perlin")) }
    Seq(None, Some(889389)).foreach { film =>
      val stored = StoredMovieRecord("Bunkier", None, MovieRecord(data = Map(enriched)), FilmId("bunkier"), Some("bunkier"))
      val d = draftWhole(Seq(bunkier), resolution(decision(film, bunkier)), Seq(stored), FilmIdCounters.empty,
        normalizer, slots, tokens, rowsOf(Seq(bunkier)))
      withClue(s"resolved to $film: ")(d.drafts.head.record.data.get(enriched._1).flatMap(_.releaseYear) shouldBe Some(2021))
    }
  }

  /** "Obcy" stored with what its title searches guessed: another film's IMDb id and rating, and the Filmweb page at `filmwebUrl`. */
  private def obcyGuessed(filmwebUrl: String): StoredMovieRecord =
    StoredMovieRecord("Obcy", Some(1979), MovieRecord(imdbId = Some(ImdbId("tt0064570")), imdbRating = Some(6.9),
      filmwebUrl = Some(filmwebUrl), filmwebRating = Some(7.1), searchTitle = Some("Obcy"),
      data = Map(Imdb -> SourceData(title = Some("Lalka")), Filmweb -> SourceData(title = Some("Obcy")), slotOf(obcy.head))),
      FilmId("obcy|1979"), Some("obcy|1979"))

  /** A film TMDB has no record of carries the IMDb id of the fallback film the resolver took for it, or none: the
   *  title-search guess it held — PL "Lalka" (2026) the 1968 film's id and its 6.9 — goes, with IMDb's rating and slot,
   *  while what other sources' own corroborated searches gave it (Filmweb's page, `TmdbLessRatingLinks`) stays. A
   *  no-match reached before every question was answered is linked by what it names alike. */
  "A stored film no TMDB film was taken for" should "carry the fallback film's IMDb id, or none, answered or not" in {
    val guessed = obcyGuessed(filmwebUrl = "https://www.filmweb.pl/film/x")
    def drafted(d: ResolverDecision) =
      draftWhole(obcy, resolution(d), Seq(guessed), FilmIdCounters.empty, normalizer, slots, tokens, rowsOf(obcy)).drafts.head.record
    val none = drafted(decision(None, obcy*))
    (none.imdbId, none.imdbRating, none.data.contains(Imdb)) shouldBe ((None, None, false))
    (none.filmwebUrl, none.filmwebRating, none.data.contains(Filmweb)) shouldBe ((Some("https://www.filmweb.pl/film/x"), Some(7.1), true))
    val taken = drafted(decision(None, obcy*).copy(fallback = Some(ResolverDecision.Fallback("imdb", "tt0079993", 0.4)))(DecisionTrace.Empty))
    (taken.imdbId, taken.imdbRating, taken.data.contains(Imdb)) shouldBe ((Some(ImdbId("tt0079993")), None, false))
    val same = drafted(decision(None, obcy*).copy(fallback = Some(ResolverDecision.Fallback("imdb", "tt0064570", 0.4)))(DecisionTrace.Empty))
    (same.imdbId, same.imdbRating, same.data.contains(Imdb)) shouldBe ((Some(ImdbId("tt0064570")), Some(6.9), true))
    val gap = drafted(decision(None, obcy*).copy(unanswered = 1)(DecisionTrace.Empty))
    thePoint {
      (gap.imdbId, gap.imdbRating, gap.filmwebUrl) shouldBe ((None, None, Some("https://www.filmweb.pl/film/x")))
    }
  }

  /** PL "Płazy. Pionierzy życia na lądzie", DE "Jeder Acker, jede Fabrik": films neither TMDB nor IMDb holds, taken by
   *  the agreement on Filmweb's or Wikidata's own id. The card links that record — its Filmweb page replacing the one a
   *  title search guessed, with that page's rating and slot — and drops the guessed IMDb id, as an IMDb fallback does. */
  it should "link the Filmweb page or Wikidata item a film standing on their id is, and no guessed IMDb id" in {
    val guessed = obcyGuessed(filmwebUrl = "https://www.filmweb.pl/film/Obcy-1979-1")
    def drafted(fallback: ResolverDecision.Fallback) = draftWhole(obcy, resolution(decision(None, obcy*).copy(fallback = Some(fallback))(
      DecisionTrace.Empty)), Seq(guessed), FilmIdCounters.empty, normalizer, slots, tokens, rowsOf(obcy)).drafts.head.record
    val filmweb = drafted(ResolverDecision.Fallback("filmweb", "10105049", 1.0, Some("Płazy. Pionierzy życia na lądzie"), Some(2023)))
    (filmweb.filmwebUrl, filmweb.filmwebRating, filmweb.data.contains(Filmweb)) shouldBe
      ((Some("https://www.filmweb.pl/film/P%C5%82azy.+Pionierzy+%C5%BCycia+na+l%C4%85dzie-2023-10105049"), None, false))
    (filmweb.imdbId, filmweb.imdbRating, filmweb.data.contains(Imdb)) shouldBe ((None, None, false))
    val same = drafted(ResolverDecision.Fallback("filmweb", "1", 1.0, Some("Obcy"), Some(1979)))   // the page it holds: kept, rated
    (same.filmwebUrl, same.filmwebRating, same.data.contains(Filmweb)) shouldBe ((Some("https://www.filmweb.pl/film/Obcy-1979-1"), Some(7.1), true))
    val wikidata = drafted(ResolverDecision.Fallback("wikidata", "Q141180912", 1.0))
    thePoint {
      (wikidata.wikidataId, wikidata.imdbId, wikidata.filmwebUrl) shouldBe ((Some(WikidataId("Q141180912")), None, Some("https://www.filmweb.pl/film/Obcy-1979-1")))
    }
  }

  "Two stored films the resolver joins" should "keep the OLDER id, retire the other and count one merge" in {
    val older = StoredMovieRecord("Lalka", Some(2026), MovieRecord(tmdbId = Some(TmdbId(1)),
      data = Map(slotOf(lalka.head))),
      FilmId("f-older"), Some("lalka|2026"))
    val newer = StoredMovieRecord("Lalka 2D PL", None, MovieRecord(tmdbAttempt = Some(models.TmdbAttempt.Legacy),
      data = Map(slotOf(lalka(1)), slotOf(lalka(2)))),
      FilmId("f-newer"), Some("lalka2dpl|"))
    val map = FilmIdCounters.of(Seq(FilmIdCounter(FilmId("f-older"), 1), FilmIdCounter(FilmId("f-newer"), 2))).toOption.get
    val p = plan(lalka, resolution(decision(Some(1), lalka*)), Seq(newer, older), map)
    p.films.map(_.id) shouldBe Seq(FilmId("f-older"))
    p.retired shouldBe Seq(FilmId("f-newer"))
    p.regroupings.merges shouldBe 1
    p.regroupings.retired shouldBe 1
    p.regroupings.moves shouldBe 2
  }

  "A stored film the resolver splits" should "stay on the larger half, the smaller getting a fresh id" in {
    val star1954 = Seq(row(Rialto, "Narodziny gwiazdy", Some(1954), Some("George Cukor")))
    val star2018 = Seq(row(Multikino, "Narodziny gwiazdy", Some(2018)), row(Helios, "Narodziny gwiazdy", Some(2018)))
    val mixed = StoredMovieRecord("Narodziny gwiazdy", Some(2018), MovieRecord(tmdbId = Some(TmdbId(2018)),
      data = (star1954 ++ star2018).map(slotOf).toMap),
      FilmId("narodzinygwiazdy|2018"), Some("narodzinygwiazdy|2018"))
    val p = plan(star1954 ++ star2018, resolution(decision(Some(2018), star2018*), decision(Some(1954), star1954*)), Seq(mixed))
    p.films.find(_.record.tmdbId.contains(TmdbId(2018))).get.id shouldBe FilmId("narodzinygwiazdy|2018")
    p.films.find(_.record.tmdbId.contains(TmdbId(1954))).get.id.value should startWith("f")
    p.regroupings.splits shouldBe 1
    p.regroupings.fresh shouldBe 1
    p.films.map(_.key).distinct.size shouldBe 2
  }

  "Two clusters the resolver matched to ONE film" should "be stored as one film: `movies` holds one document per TMDB id" in {
    val p = plan(lalka, resolution(decision(Some(1), lalka.take(2)*), decision(Some(1), lalka.drop(2)*)))
    p.films.map(_.members.toSet) shouldBe Seq(lalka.map(_.listing.key).toSet)
  }

  "Two films one title and year name" should "be stored under two keys, the older plain" in {
    val a = Seq(row(Multikino, "Lalka", Some(2026), Some("Maciej Kawalski")), row(Helios, "Lalka", Some(2026), Some("Maciej Kawalski")))
    val b = Seq(row(Rialto, "Lalka", Some(2026), Some("Someone Else")))
    val p = plan(a ++ b, resolution(decision(None, a*), decision(None, b*)))
    p.films.map(_.key).toSet shouldBe Set("lalka|2026", s"lalka~${p.films.map(_.counter).max}|2026")
    p.films.find(_.key == "lalka|2026").get.members.toSet shouldBe a.map(_.listing.key).toSet
  }

  // Kino Iluzjon prints two "Lalka"s under two pages, one key's worth of title (Has 1968 at /2457, Kawalski 2026 at /7917).
  // Before the build was guarded, the 1968 film's slot was built over the 2026 one's and kept its year, director and
  // runtime under its own page's url (prod, 2026-10-06) — carried on as the page's own ever since.
  private val hasPage      = "https://www.iluzjon.fn.org.pl/filmy/info/2457/lalka.html"
  private val kawalskiPage = "https://www.iluzjon.fn.org.pl/filmy/info/7917/lalka.html"
  private val hasRead      = SourceData(releaseYear = Some(1968), director = Seq("Wojciech Jerzy Has"), runtimeMinutes = Some(159))
  private val kawalskiRead = SourceData(releaseYear = Some(2026), director = Seq("Maciej Kawalski"), runtimeMinutes = Some(162))
  private def readingPages(reads: String => Option[SourceData]): VenuePageFacts =
    (cinema, page) => if cinema == KinoApollo then reads(page) else None
  private val bothRead = readingPages(Map(hasPage -> hasRead, kawalskiPage -> kawalskiRead).get)
  private def detailOf(slot: SourceData) = (slot.filmUrl, slot.releaseYear, slot.director, slot.runtimeMinutes)

  "A venue's two films under one title" should "each hold their own page's detail, a slot polluted by the other's healed" in {
    val has      = row(KinoApollo, "Lalka", page = Some(hasPage))
    val kawalski = row(KinoApollo, "Lalka", page = Some(kawalskiPage), hours = Seq(3))
    val polluted = slotOf(has) match { case (source, slot) => source -> slot.copy(releaseYear = Some(2026),
      director = Seq("Maciej Kawalski"), runtimeMinutes = Some(162)) }
    val stored   = StoredMovieRecord("Lalka", Some(1968), MovieRecord(tmdbId = Some(TmdbId(1968)), data = Map(polluted)), FilmId("f-has"), Some("lalka|1968"))
    val p = plan(Seq(has, kawalski), resolution(decision(Some(1968), has), decision(Some(2026), kawalski)), Seq(stored), pages = bothRead)
    def venueSlotsOf(film: Int) = p.films.find(_.record.tmdbId.contains(TmdbId(film))).get.record.data.collect {
      case (CinemaShowing(KinoApollo, _), slot) => detailOf(slot) }
    venueSlotsOf(1968) shouldBe Seq((Some(hasPage), Some(1968), Seq("Wojciech Jerzy Has"), Some(159)))
    venueSlotsOf(2026) shouldBe Seq((Some(kawalskiPage), Some(2026), Seq("Maciej Kawalski"), Some(162)))
  }

  // A venue that prints one film under a page per date (Kino Nowe Horyzonty's "Lalka" at op.s?id=22790 and id=23157)
  // keeps it one slot: only pages whose reads name two films are told apart, so no other slot's key moves.
  it should "keep two slots, each its own page's, when one film is drafted with both — and one slot for one film's two pages" in {
    val has      = row(KinoApollo, "Lalka", page = Some(hasPage))
    val kawalski = row(KinoApollo, "Lalka", page = Some(kawalskiPage), hours = Seq(3))
    val folded   = plan(Seq(has, kawalski), resolution(decision(Some(2026), has, kawalski)), pages = bothRead)
    val atVenue  = folded.films.head.record.data.toSeq.collect { case (s @ CinemaShowing(KinoApollo, _), slot) => s -> slot }
    atVenue.map(s => detailOf(s._2)) should contain theSameElementsAs Seq(
      (Some(hasPage), Some(1968), Seq("Wojciech Jerzy Has"), Some(159)), (Some(kawalskiPage), Some(2026), Seq("Maciej Kawalski"), Some(162)))
    atVenue.map(_._2.showtimes.size).sum shouldBe 3

    val oneFilm = plan(Seq(has, kawalski), resolution(decision(Some(2026), has, kawalski)),
      pages = readingPages(Map(hasPage -> kawalskiRead, kawalskiPage -> kawalskiRead).get))
    thePoint {
      oneFilm.films.head.record.data.keySet shouldBe Set(normalizer.slotKey(KinoApollo, "Lalka"))
    }
  }

  // DE Schauburg Karlsruhe (recording 38326582997) bills Oakley's 2026 "Sinn und Sinnlichkeit (OmU)" with its year and the
  // "(OV)" print without one, beside Ang Lee's "Sinn und Sinnlichkeit" (1996): the two prints folded into one slot of the
  // 2026 film under the yearless row's facts, and a slot naming no year could no longer tell the 2026 print from Lee's film.
  "A venue's two prints of one film, one dated" should "fold into one slot carrying the date" in {
    val dated    = row(KinoApollo, "Lalka 3D", Some(2026))
    val undated  = row(KinoApollo, "Lalka 2D", hours = Seq(3))
    val folded   = plan(Seq(dated, undated), resolution(decision(Some(2026), dated, undated)))
    val atVenue  = folded.films.head.record.data.toSeq.collect { case (CinemaShowing(KinoApollo, _), slot) => slot }
    atVenue.map(slot => (slot.releaseYear, slot.showtimes.size)) shouldBe Seq((Some(2026), 3))
  }

  // A page read lands in venue_pages and the slot memo's key reads it: no listing moved, yet the slot is built anew.
  "A venue slot" should "be built again when its page's read moves, its listings unmoved" in {
    val has   = row(KinoApollo, "Lalka", page = Some(hasPage))
    val reads = scala.collection.mutable.Map.empty[String, SourceData]
    val built = readingPages(reads.get)
    val memo  = new VenueSlotMemo(0L)
    val r     = resolution(decision(Some(1968), has))
    def yearDrafted = {
      val d = draftWhole(Seq(has), r, Nil, FilmIdCounters.empty, normalizer, slots, tokens, rowsOf(Seq(has)), memo, built)
      memo.endTick()
      d.drafts.head.record.data.values.flatMap(_.releaseYear).toSeq
    }
    yearDrafted shouldBe Nil
    reads(hasPage) = hasRead
    thePoint {
      yearDrafted shouldBe Seq(1968)
    }
  }

  // A venue printing one film under a page per event (bilety24's `/wydarzenie/?id=N`) holds one slot for them, built over
  // the stored slot only while that names the representative's page (`CinemaSlotBuilder`'s other-page guard): a stored
  // slot the listing landing rewrote under another of the film's pages, nothing it carries moved, builds otherwise.
  "A venue slot" should "be built again when the slot it is built over names another of its pages, nothing it carries moved" in {
    val first  = row(KinoApollo, "Lalka", page = Some("https://apollo/wydarzenie/?id=1"))
    val second = row(KinoApollo, "Lalka", page = Some("https://apollo/wydarzenie/?id=2"), hours = Seq(3))
    val r      = resolution(decision(Some(1), first, second))
    def storedUnder(page: ProjectedListing) = slotOf(page) match {
      case (source, slot) => StoredMovieRecord("Lalka", None, MovieRecord(tmdbId = Some(TmdbId(1)),
        data = Map(source -> slot.copy(synopsis = Some("Z detalu.")))), FilmId("f-lalka"), Some("lalka"))
    }
    def synopsis(stored: StoredMovieRecord, memo: VenueSlotMemo) = {
      val d = draftWhole(Seq(first, second), r, Seq(stored), FilmIdCounters.empty, normalizer, slots, tokens,
        rowsOf(Seq(first, second)), memo)
      memo.endTick()
      d.drafts.head.record.data.collect { case (CinemaShowing(KinoApollo, _), slot) => slot.synopsis }.toSeq
    }
    val built = Seq(first, second).map(page => synopsis(storedUnder(page), VenueSlotMemo.none))
    built.distinct.size shouldBe 2
    val memo = new VenueSlotMemo(0L)
    thePoint {
      Seq(first, second).map(page => synopsis(storedUnder(page), memo)) shouldBe built
    }
  }

  "A venue printing one listing twice" should "keep both rows' showtimes on the film (P4)" in {
    val twice = Seq(row(Multikino, "Lalka", Some(2026), hours = Seq(0)), row(Multikino, "Lalka", Some(2026), hours = Seq(48)))
    twice.map(_.listing.key).distinct.size shouldBe 1
    val p = plan(twice, resolution(decision(Some(1), twice.head)))
    thePoint {
      p.films.head.record.data.values.flatMap(_.showtimes).map(_.dateTime).toSet shouldBe Set(start, start.plusHours(48))
    }
  }

  "The plan" should "not depend on the order the listings, decisions or stored films arrive in (P1)" in {
    val r = resolution(decision(Some(1), lalka*), decision(None, obcy*))
    val once = plan(lalka ++ obcy, r)
    val rng = new scala.util.Random(2026)
    (1 to 10).foreach { _ =>
      val shuffled = Resolution(rng.shuffle(r.decisions), r.nodes, r.familyOf, r.edges, r.queries, 0, 0, 0, 0, 0, Map.empty)
      plan(rng.shuffle(lalka ++ obcy), shuffled) shouldBe once
    }
  }

  // A slot memo's fingerprints outlive the worker (`VenueSlotFingerprints`): one that read a roster venue by its
  // identity hash — a `UsCinema` is an instance, a new one each JVM — would never match after a restart.
  "A venue slot's fingerprint" should "be the same for the same venue in another JVM, where its roster instance is another" in {
    def venue = new models.UsCinema("Regal Union Square", "Union Square")
    def cm(cinema: Cinema) = CinemaMovie(Movie("Dune", releaseYear = Some(2021)), cinema, None, Some("https://regal/dune"), None, Nil, Nil,
      Seq(Showtime(start, None)))
    val (one, other) = (venue, venue)
    one should not be theSameInstanceAs(other)
    ProjectedListing.rowDigest(cm(one)) shouldBe ProjectedListing.rowDigest(cm(other))
    val key = VenueSlotMemo.Key(one.displayName, 1, 2, 3, 1)
    def lean(cinema: Cinema) = Seq((CinemaShowing(cinema, "dune"): models.Source) ->
      models.ShowtimesDigest.stripSlot(SourceData(title = Some("Dune"), showtimes = cm(cinema).showtimes)))
    thePoint {
      VenueSlotMemo.fingerprint(7L, key, lean(one)) shouldBe VenueSlotMemo.fingerprint(7L, key, lean(other))
      VenueSlotMemo.fingerprint(7L, key, lean(one)) should not be VenueSlotMemo.fingerprint(8L, key, lean(one))
      VenueSlotMemo.fingerprint(7L, key.copy(rows = 9), lean(one)) should not be VenueSlotMemo.fingerprint(7L, key, lean(one))
    }
  }

  // A deploy that changes the slot code or the title rules changes the environment every fingerprint is made under:
  // nothing the last run recorded can match, so a restarted memo must not fingerprint each venue's stored slots to
  // find that out — a US first tick spent ~14 GB in `draft` doing it, on top of building every slot.
  "A memo seeded by a run under another environment" should "not read a venue's stored slots, and one seeded under its own should" in {
    val key  = VenueSlotMemo.Key("Kino Muza", 1, 2, 3, 1)
    val lean = Seq((CinemaShowing(KinoMuza, "lalka"): models.Source) ->
      models.ShowtimesDigest.stripSlot(SourceData(title = Some("Lalka"), showtimes = Seq(Showtime(start, None)))))
    val before = new VenueSlotMemo(7L)
    before.lookup(key) shouldBe None
    before.store(key, lean, keep = true)
    before.endTick()
    var reads = 0
    def stored = { reads += 1; Some(lean) }

    val otherBuild = new VenueSlotMemo(8L)
    otherBuild.seed(before.fingerprints)
    otherBuild.lookup(key, stored) shouldBe None
    reads shouldBe 0

    val sameBuild = new VenueSlotMemo(7L)
    sameBuild.seed(before.fingerprints)
    thePoint {
      sameBuild.lookup(key, stored) shouldBe Some(lean)
      reads shouldBe 1
    }
  }
}

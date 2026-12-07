package services.identity
package adapters

import services.identitymodel.IdentityModelService
import services.lookupfill.{NormalizingHttpFetch, StoredFirstLookups, StoredTmdbLookups, TmdbIdentityLookups, TmdbNormalizer}
import services.tmdb.{InMemoryTmdbDocuments, TmdbDocuments, TmdbKind, TmdbStore}
import tools.SpecPool
import tools.SpecTimeouts

import clients.HttpTmdbClient
import services.lookupfill.TmdbIdentityReads.*
import clients.tools.{AnyMethodByUrlHttpFetch, FakeHttpFetch, FixtureFile}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.{HttpStatusException, MutableClock, TestWiring}

import scala.collection.mutable
import scala.jdk.CollectionConverters._
import scala.util.{Failure, Success}
import services.identity.measures.{FallbackIds, Film, Listing, TmdbFilmRecord}
import services.identity.vocabulary.{Answer, CandidateQuery, DetailFacts, Hit, ObservationReads, PopularityBucket}
import services.identity.vocabulary.ProseWords

/** TMDB's answers normalized as they are fetched: read back exactly as the client parses them, with
 *  one film, one person and one question each, and moved — announced — only when a value the
 *  resolver reads changes. */
class TmdbStoreSpec extends AnyFlatSpec with Matchers {

  private val film = 1018
  private val language = "pl-PL"

  private final class World {
    val clock   = new MutableClock(TestWiring.FixedInstant)
    val docs    = new InMemoryTmdbDocuments
    val store   = new TmdbStore(docs, clock)
    val changed = mutable.ArrayBuffer.empty[String]
    store.onChanged(key => changed += key)
    val normalizer = new TmdbNormalizer(store)
    def lookups = new StoredTmdbLookups(store, language, UnansweredTmdbLookups, new ObservationReads)
    /** A store over these documents counting each read it makes of them: the counter and the store. */
    def countingStore(): (java.util.concurrent.atomic.AtomicInteger, TmdbStore) = {
      val gets = new java.util.concurrent.atomic.AtomicInteger()
      val counted = new TmdbDocuments {
        def get(kind: TmdbKind, ids: Seq[String]) = { gets.incrementAndGet(); docs.get(kind, ids) }
        def put(kind: TmdbKind, d: Seq[(String, org.bson.BsonDocument)]) = docs.put(kind, d)
      }
      (gets, new TmdbStore(counted, clock))
    }
  }

  private def local(popularity: Double = 8.8983) =
    s"""{"id":$film,"title":"Mulholland Drive","original_title":"Mulholland Drive","release_date":"2001-06-06","runtime":146,
       |"popularity":$popularity,"imdb_id":"tt0166924","production_countries":[{"iso_3166_1":"FR","name":"France"}],"origin_country":["US"],
       |"overview":"…","genres":[{"id":18,"name":"Dramat"}],"credits":{"cast":[{"name":"Naomi Watts"}],
       |"crew":[{"job":"Director","name":"David Lynch"},{"job":"Writer","name":"David Lynch"}]},"release_dates":{"results":[]}}""".stripMargin
  private val english =
    s"""{"id":$film,"title":"Mulholland Drive","popularity":8.8983,"alternative_titles":{"titles":[{"iso_3166_1":"US","title":"Mulholland Dr."}]}}"""
  private def url(append: String, lang: String) = s"https://api.themoviedb.org/3/movie/$film?language=$lang&append_to_response=$append"

  "a film's record" should "read back as the client's own parse of its two responses, popularity to its bucket" in {
    val w = new World
    val observed = new NormalizingHttpFetch(new FakeHttpFetch("08-06-2026", strict = true), w.normalizer)
    val client   = new HttpTmdbClient(observed, apiKey = Some(settings.TmdbApiKey("k")))
    val parsed   = client.identityRecord(film)
    parsed shouldBe defined
    w.lookups.film(film) shouldBe Answer.Known(parsed.map(f => f.copy(popularity = f.popularity.map(p => PopularityBucket.rounded(p)))))
    // What a film document holds: the two cut-down partials and the record — never the body's cast or synopsis.
    val stored = w.docs.get(TmdbKind.Film, Seq(film.toString))(film.toString)
    stored.keySet should contain allOf ("local", "english", "record")
    stored.toJson should not include "\"overview\""
  }

  // The normalizer parses each response to file it, then the client parses the very same body: shared,
  // a film record's two responses are parsed once each, and what is filed and answered is unchanged.
  it should "read back the same when the normalizer and the client share their parses" in {
    def read(shared: Boolean) = {
      val w        = new World
      val bodies   = new tools.JsonBodies
      val observed = new NormalizingHttpFetch(new FakeHttpFetch("08-06-2026", strict = true),
                                              if (shared) new TmdbNormalizer(w.store, bodies) else w.normalizer)
      val client   = new HttpTmdbClient(observed, apiKey = Some(settings.TmdbApiKey("k")),
                                    bodies = if (shared) bodies else new tools.JsonBodies)
      (client.identityRecord(film), w.lookups.film(film), w.docs.get(TmdbKind.Film, Seq(film.toString)))
    }
    read(shared = true) shouldBe read(shared = false)
  }

  it should "not move, nor wake anyone, when a re-fetch changes only popularity within its bucket" in {
    val w = new World
    w.normalizer.filed("GET", url("credits,release_dates", language), Success(local()))
    w.normalizer.filed("GET", url("alternative_titles", "en-US"), Success(english))
    val first = w.docs.get(TmdbKind.Film, Seq(film.toString))
    w.changed.clear()
    w.clock.advance(java.time.Duration.ofDays(1))
    w.normalizer.filed("GET", url("credits,release_dates", language), Success(local(popularity = 9.7))) // 8.9 → 9.7: bucket 3 both
    w.changed shouldBe empty
    w.docs.get(TmdbKind.Film, Seq(film.toString)) shouldBe first                                          // changedAt too
    w.normalizer.filed("GET", url("credits,release_dates", language), Success(local(popularity = 17.0))) // bucket 4
    w.changed shouldBe Seq(TmdbStore.keyOf(TmdbKind.Film, film.toString))
  }

  it should "keep the day the film was released, not only its year: a broadcast's air date" in {
    val w = new World
    w.normalizer.filed("GET", url("credits,release_dates", language), Success(local()))
    w.normalizer.filed("GET", url("alternative_titles", "en-US"), Success(english))
    w.lookups.film(film).answered.flatten.flatMap(_.released) shouldBe Some(java.time.LocalDate.of(2001, 6, 6))
  }

  // What the rating schedule holds a still-unrated film's premiere week by (`PremiereRatingWatch`).
  it should "answer each recorded film's release date, and none for a film it holds no record of" in {
    val w = new World
    w.normalizer.filed("GET", url("credits,release_dates", language), Success(local()))
    w.normalizer.filed("GET", url("alternative_titles", "en-US"), Success(english))
    w.store.releasedOn(Seq(film, 4242)) shouldBe Map(film -> java.time.LocalDate.of(2001, 6, 6))
  }

  "a search's hit" should "stand in for a film until its record arrives, then give way to it" in {
    val w = new World
    val search = """{"results":[{"id":1018,"title":"Mulholland Dr.","original_title":"Mulholland Drive","release_date":"2001-06-06","popularity":8.9}]}"""
    w.normalizer.filed("GET", s"https://api.themoviedb.org/3/search/movie?language=$language&include_adult=false&query=Mulholland", Success(search))
    w.lookups.candidates(CandidateQuery.Title("Mulholland")) shouldBe
      Answer.Known(Seq(Hit(film, "Mulholland Dr.", Some("Mulholland Drive"), Some(2001), PopularityBucket.representative(3))))
    w.lookups.film(film) shouldBe Answer.Unknown                                                    // no record yet: the fill's question
    w.normalizer.filed("GET", url("credits,release_dates", language), Success(local()))
    w.normalizer.filed("GET", url("alternative_titles", "en-US"), Success(english))
    w.docs.get(TmdbKind.Film, Seq(film.toString))(film.toString).containsKey("hit") shouldBe false
    w.lookups.candidates(CandidateQuery.Title("Mulholland")).answered.get.map(_.title) shouldBe Seq("Mulholland Drive")
  }

  // A refreshed search only names its films: it is not a fetch of their records. Re-stamping each named film
  // (`fetchedAt`) once it was a day old made every re-asked question ~20 film writes — DE's tmdb_films took
  // ~4.8 writes/s, the fill's whole pace, for records that had not changed (2026-10-04).
  it should "not write a film whose record it names again, however long ago that record was fetched" in {
    val w = new World
    w.normalizer.filed("GET", url("credits,release_dates", language), Success(local()))
    w.normalizer.filed("GET", url("alternative_titles", "en-US"), Success(english))
    val before = w.docs.get(TmdbKind.Film, Seq(film.toString))(film.toString)
    w.clock.advance(java.time.Duration.ofMillis((TmdbStore.RenewEvery * 3).toMillis))
    val search = """{"results":[{"id":1018,"title":"Mulholland Dr.","original_title":"Mulholland Drive","release_date":"2001-06-06","popularity":8.9}]}"""
    w.normalizer.filed("GET", s"https://api.themoviedb.org/3/search/movie?language=$language&include_adult=false&query=Mulholland", Success(search))
    w.docs.get(TmdbKind.Film, Seq(film.toString))(film.toString) shouldBe before
  }

  // Two searches naming one film carry the popularity TMDB had when each was fetched. The film holds ONE hit,
  // so which bucket the resolver's `popularity.log2` reads must not depend on which search was filed last.
  it should "hold the same hit for a film however the searches naming it arrive" in {
    def search(popularity: Double) =
      s"""{"results":[{"id":1018,"title":"Mulholland Dr.","original_title":"Mulholland Drive","release_date":"2001-06-06","popularity":$popularity}]}"""
    def searchUrl(query: String) = s"https://api.themoviedb.org/3/search/movie?language=$language&include_adult=false&query=$query"
    val answers = Seq("Mulholland" -> search(8.9), "Mulholland%20Drive" -> search(40.0))      // buckets 3 and 5
    def read(order: Seq[(String, String)]) = {
      val w = new World
      order.foreach { case (query, body) => w.normalizer.filed("GET", searchUrl(query), Success(body)) }
      Seq("Mulholland", "Mulholland Drive").map(q => w.lookups.candidates(CandidateQuery.Title(q)))
    }
    read(answers) shouldBe read(answers.reverse)
    read(answers).head shouldBe
      Answer.Known(Seq(Hit(film, "Mulholland Dr.", Some("Mulholland Drive"), Some(2001), PopularityBucket.representative(5))))
  }

  "a 404" should "be read as the client reads it: a record's missing half, a person with no credits; a search's is no answer" in {
    val w = new World
    w.normalizer.filed("GET", url("credits,release_dates", language), Failure(new HttpStatusException(404, "GET", "…", None)))
    w.normalizer.filed("GET", url("alternative_titles", "en-US"), Success(english))
    w.lookups.film(film).answered.flatten.map(_.directors) shouldBe Some(Some(Nil))                 // `{"crew":[]}`: known, none
    w.normalizer.filed("GET", s"https://api.themoviedb.org/3/search/movie?language=$language&include_adult=false&query=Nic",
      Failure(new HttpStatusException(404, "GET", "…", None)))
    w.lookups.candidates(CandidateQuery.Title("Nic")) shouldBe Answer.Unknown
    w.normalizer.filed("GET", s"https://api.themoviedb.org/3/search/movie?language=$language&include_adult=false&query=Nic",
      Failure(new java.io.IOException("reset")))
    w.lookups.candidates(CandidateQuery.Title("Nic")) shouldBe Answer.Unknown
  }

  "a model over the store" should "take up with every question a gap, decide once the fill's answers are normalized in, and sleep through popularity drift" in {
    import models.{Movie, CinemaMovie, Multikino, Showtime}
    val w        = new World
    val reads    = new ObservationReads
    val titles   = services.movies.SingleCountryNormalizer.titleNormalizer
    val listings = Listing.distinct(Listing.all(Seq(Multikino -> Seq(CinemaMovie(Movie("Lalka", releaseYear = Some(2025)), Multikino, None,
      Some("Multikino/Lalka"), None, Nil, Nil, Seq(Showtime(java.time.LocalDateTime.of(2026, 10, 1, 18, 0), None))))), titles))
    val (service, model) = modelOver(w, reads, listings, new StoredTmdbLookups(w.store, language, UnansweredTmdbLookups, reads))
    service.takeUp()
    model().decisions.flatMap(_.film) shouldBe empty
    val gaps = model().gaps
    gaps.queries should not be empty

    // The fill: each gap asked of TMDB, the answers normalized in as they arrive.
    def record(id: Int, year: Int, director: String, popularity: Double) = Seq(
      s"https://api.themoviedb.org/3/movie/$id?language=$language&append_to_response=credits,release_dates" ->
        s"""{"id":$id,"title":"Lalka","original_title":"Lalka","release_date":"$year-01-01","popularity":$popularity,"credits":{"crew":[{"job":"Director","name":"$director"}]}}""",
      s"https://api.themoviedb.org/3/movie/$id?language=en-US&append_to_response=alternative_titles" ->
        s"""{"id":$id,"title":"The Doll","popularity":$popularity,"alternative_titles":{"titles":[]}}""")
    def fill(popularity: Double): Unit = {
      gaps.queries.collect { case CandidateQuery.Title(text) => text }.foreach { text =>
        w.normalizer.filed("GET", s"https://api.themoviedb.org/3/search/movie?language=$language&include_adult=false&query=${java.net.URLEncoder.encode(text, "UTF-8")}",
          Success(s"""{"results":[{"id":2,"title":"Lalka","original_title":"Lalka","release_date":"2025-09-19","popularity":$popularity},
                     |{"id":1,"title":"Lalka","original_title":"Lalka","release_date":"1968-02-02","popularity":3.5}]}""".stripMargin))
      }
      (record(1, 1968, "Wojciech Has", 3.5) ++ record(2, 2025, "Maciej Kawalski", popularity)).foreach { case (u, b) => w.normalizer.filed("GET", u, Success(b)) }
    }
    fill(popularity = 12.4)
    service.drain() shouldBe defined
    model().decisions.flatMap(_.film) shouldBe Seq(2)
    fill(popularity = 13.1)                                                    // tomorrow's re-fetch: same bucket
    service.drain() shouldBe None
  }

  /** The model holds a film's record in more than one place: the corpus keeps the one it read, and a family's resolve asks
   *  it again for itself (`CandidateGeneration.records`) -- live on a gap, its filing announced as that question's own,
   *  which excused the question from waking. The corpus's copy stayed the gap it read before, and every later filing
   *  of the record was the same content, announced to no one: after a TMDB outage 359 UK records stayed gaps for good
   *  and Odeon Cabot Circus's "The Hunger Games: Catching Fire (2026)" took Sunrise on the Reaping (Main #2712, #2716,
   *  #2717). A filing by a question the model still holds unanswered wakes it. */
  "a record filed by its own question's ask elsewhere" should "still be read by the model that holds it as a gap" in {
    import models.{Movie, CinemaMovie, Multikino, Showtime}
    val w        = new World
    val reads    = new ObservationReads
    val titles   = services.movies.SingleCountryNormalizer.titleNormalizer
    val listings = Listing.distinct(Listing.all(Seq(Multikino -> Seq(CinemaMovie(Movie("Lalka", releaseYear = Some(2025)), Multikino, None,
      Some("Multikino/Lalka"), None, Nil, Nil, Seq(Showtime(java.time.LocalDateTime.of(2026, 10, 1, 18, 0), None))))), titles))
    val (search, records) = lalka(popularity = 12.4).partition(_._1.contains("/search/"))
    search.foreach { case (u, b) => w.normalizer.filed("GET", u, Success(b)) }   // the search answered, no record yet
    val (service, model) = modelOver(w, reads, listings, new StoredTmdbLookups(w.store, language, UnansweredTmdbLookups, reads))
    service.takeUp()
    model().gaps.films shouldBe Set(1, 2)
    // each record asked and filed by its own question's ask -- as a family's resolve asks it, the store first, then live
    // -- not by the corpus's
    val family = new StoredTmdbLookups(w.store, language, UnansweredTmdbLookups, reads)
    Seq(1, 2).foreach { id =>
      family.film(id) shouldBe Answer.Unknown
      records.filter(_._1.contains(s"/movie/$id?")).foreach { case (u, b) => w.normalizer.filed("GET", u, Success(b)) }
    }
    service.drain()
    model().gaps.films shouldBe empty
    model().decisions.flatMap(_.film) shouldBe Seq(2)
  }

  /** Main #3325's shape: TMDB down through the take-up, so the model's corpus reads both records `Failed` (given up on);
   *  TMDB back, a family's round asks them live for itself (`CandidateGeneration.records`), its own filings -- and reads
   *  them back after those filings. The corpus still holds `Failed`: the drain must read the records the round filed. */
  "a record given up on in an outage and filed by another round once TMDB is back" should "reach the model's take" in {
    import models.{Movie, CinemaMovie, Multikino, Showtime}
    val w        = new World
    val reads    = new ObservationReads
    val titles   = services.movies.SingleCountryNormalizer.titleNormalizer
    val listings = Listing.distinct(Listing.all(Seq(Multikino -> Seq(CinemaMovie(Movie("Lalka", releaseYear = Some(2025)), Multikino, None,
      Some("Multikino/Lalka"), None, Nil, Nil, Seq(Showtime(java.time.LocalDateTime.of(2026, 10, 1, 18, 0), None))))), titles))
    val (search, records) = lalka(popularity = 12.4).partition(_._1.contains("/search/"))
    search.foreach { case (u, b) => w.normalizer.filed("GET", u, Success(b)) }    // the search answered before the outage
    val down = new java.util.concurrent.atomic.AtomicBoolean(true)
    val tmdb = new LiveTmdb(w, popularity = 12.4) {
      override def film(tmdbId: Int): Answer[Option[Film]] =
        if (down.get) Answer.Unknown
        else { records.filter(_._1.contains(s"/movie/$tmdbId?")).foreach { case (u, b) => w.normalizer.filed("GET", u, Success(b)) }; w.lookups.film(tmdbId) }
    }
    val memory = new services.tmdb.QuestionMemory(new InMemoryTmdbDocuments, language)
    val (service, model) = modelOver(w, reads, listings, new StoredFirstLookups(new StoredTmdbLookups(w.store, language,
        UnansweredTmdbLookups, reads), _ => tmdb, w.clock, services.lookupfill.LiveAsks.remembered(memory, _ => down.get)))
    service.takeUp()
    model().gaps.films shouldBe Set(1, 2)                                        // Failed: held open, not asked again in its backoff
    down.set(false)
    new StoredFirstLookups(new StoredTmdbLookups(w.store, language, UnansweredTmdbLookups, reads), _ => tmdb, w.clock)
      .fetch(AnswerSource.Questions(records = Seq(1, 2))).records.values.forall(_.isAnswered) shouldBe true
    service.drain() shouldBe defined
    model().gaps.films shouldBe empty
    model().decisions.flatMap(_.film) shouldBe Seq(2)
  }

  /** A model of `listings` over `lookups`, told of every store filing as the worker wires it (`IdentityModelWiring`):
   *  the service, and the model its take-up built. */
  private def modelOver(w: World, reads: ObservationReads, listings: Seq[Listing], lookups: IdentityLookups): (IdentityModelService, () => IncrementalResolver) = {
    var model = Option.empty[IncrementalResolver]
    val titles = services.movies.SingleCountryNormalizer.titleNormalizer
    val service = new IdentityModelService(
      () => { val m = new IncrementalResolver(new TrackedLookups(lookups, reads), titles, IdentityCalibration.resolver); model = Some(m); m },
      reads, () => listings, titles, scala.concurrent.duration.Duration(1, "second"), java.util.concurrent.Executors.newSingleThreadScheduledExecutor(),
      clock = _root_.tools.SpecClock.Pinned)
    w.store.onChanged(service.observed)
    (service, () => model.get)
  }

  /** What TMDB answers for "Lalka": its search, and both films' two responses each. */
  private def lalka(popularity: Double): Seq[(String, String)] = {
    def record(id: Int, year: Int, director: String, popularity: Double) = Seq(
      s"https://api.themoviedb.org/3/movie/$id?language=$language&append_to_response=credits,release_dates" ->
        s"""{"id":$id,"title":"Lalka","original_title":"Lalka","release_date":"$year-01-01","popularity":$popularity,"credits":{"crew":[{"job":"Director","name":"$director"}]}}""",
      s"https://api.themoviedb.org/3/movie/$id?language=en-US&append_to_response=alternative_titles" ->
        s"""{"id":$id,"title":"The Doll","popularity":$popularity,"alternative_titles":{"titles":[]}}""")
    Seq(s"https://api.themoviedb.org/3/search/movie?language=$language&include_adult=false&query=Lalka" ->
      s"""{"results":[{"id":2,"title":"Lalka","original_title":"Lalka","release_date":"2025-09-19","popularity":$popularity},
         |{"id":1,"title":"Lalka","original_title":"Lalka","release_date":"1968-02-02","popularity":3.5}]}""".stripMargin) ++
      record(1, 1968, "Wojciech Has", 3.5) ++ record(2, 2025, "Maciej Kawalski", popularity)
  }
  /** TMDB asked live for the model's gaps, as a hermetic convergence boot over an empty store asks it: each answer filed
   *  into the store as it is fetched (`NormalizingHttpFetch`), and answered with the RAW popularity TMDB states. */
  private class LiveTmdb(w: World, popularity: Double) extends IdentityLookups {
    val asked = new java.util.concurrent.atomic.AtomicInteger()
    private def fetched(): Unit = { asked.incrementAndGet(); lalka(popularity).foreach { case (u, b) => w.normalizer.filed("GET", u, Success(b)) } }
    def hasDetail(listing: Listing): Boolean = false
    def detail(listing: Listing): Answer[Option[DetailFacts]] = Answer.Known(None)
    def candidates(query: CandidateQuery): Answer[Seq[Hit]] = query match {
      case CandidateQuery.Title("Lalka") => fetched()
        Answer.Known(Seq(Hit(2, "Lalka", Some("Lalka"), Some(2025), popularity), Hit(1, "Lalka", Some("Lalka"), Some(1968), 3.5)))
      case _ => Answer.Known(Nil)
    }
    def film(tmdbId: Int): Answer[Option[Film]] = { fetched(); w.lookups.film(tmdbId) }
  }

  /** DE Caligari's "ES (ULRICH SCHAMONI)": IMDb's suggestions for the title (recording 38713274617, the same URL) name
   *  Schamoni as a director, so the title's credit walks his films — the 1966 "Es" no search of "Es" reaches. Filed as
   *  the fetches are, read back as `TmdbIdentityLookups` reads them live. */
  "a title closing on its director" should "walk the films of the director IMDb suggests by that name, once each answer is filed" in {
    val w     = new World
    val query = CandidateQuery.TitleCredit("ES (ULRICH SCHAMONI)")
    w.lookups.candidates(query) shouldBe Answer.Unknown                                  // no suggestions filed: a gap
    val suggestions = FixtureFile.resource("fixtures/imdb/suggestion_es_ulrich_schamoni.json")
    w.normalizer.filed("GET", services.enrichment.ImdbClient.suggestionUrl("ES (ULRICH SCHAMONI)"), Success(suggestions))
    w.lookups.candidates(query) shouldBe Answer.Unknown                                  // his person search not filed yet
    w.normalizer.filed("GET", "https://api.themoviedb.org/3/search/person?query=Ulrich%20Schamoni",
      Success("""{"results":[{"id":77,"name":"Ulrich Schamoni","known_for_department":"Directing"}]}"""))
    w.normalizer.filed("GET", "https://api.themoviedb.org/3/person/77/movie_credits",
      Success("""{"crew":[{"id":133035,"title":"Es","original_title":"Es","release_date":"1966-03-17","popularity":0.76,"department":"Directing","job":"Director"}]}"""))
    w.lookups.candidates(query).answered.map(_.map(_.tmdbId)) shouldBe Some(Seq(133035))
    // a bracket naming nobody IMDb suggests as a director walks nothing
    w.normalizer.filed("GET", services.enrichment.ImdbClient.suggestionUrl("ES (ULRIKA MOUYEMA)"), Success(suggestions))
    w.lookups.candidates(CandidateQuery.TitleCredit("ES (ULRIKA MOUYEMA)")) shouldBe Answer.Known(Nil)
  }

  /** Schamoni's suggestions, his person search and his credits, filed as the live ask files them. */
  private def schamoni(w: World, suggestions: String = FixtureFile.resource("fixtures/imdb/suggestion_es_ulrich_schamoni.json")): Unit = {
    w.normalizer.filed("GET", services.enrichment.ImdbClient.suggestionUrl("ES (ULRICH SCHAMONI)"), Success(suggestions))
    w.normalizer.filed("GET", "https://api.themoviedb.org/3/search/person?query=Ulrich%20Schamoni",
      Success("""{"results":[{"id":77,"name":"Ulrich Schamoni","known_for_department":"Directing"}]}"""))
    w.normalizer.filed("GET", "https://api.themoviedb.org/3/person/77/movie_credits",
      Success("""{"crew":[{"id":133035,"title":"Es","original_title":"Es","release_date":"1966-03-17","popularity":0.76,"department":"Directing","job":"Director"}]}"""))
  }

  // The never-read counter (docs/design/resolver-answer-snapshot.md, item 8): what a round's batched store read fetched
  // that no answer read. A director's walk fetches the hits of every film his people directed AND wrote, and reads the
  // written ones only for a person who directed none: each written film here is fetched for nothing. (At the base the
  // person search's own ids, its people, were fetched as films' hits too: found by this counter, 2 then.)
  "a round's batched store read" should "count what it fetched and no answer read" in {
    val w = new World
    w.normalizer.filed("GET", "https://api.themoviedb.org/3/search/person?query=Ulrich%20Schamoni",
      Success("""{"results":[{"id":77,"name":"Ulrich Schamoni","known_for_department":"Directing"}]}"""))
    w.normalizer.filed("GET", "https://api.themoviedb.org/3/person/77/movie_credits",
      Success("""{"crew":[{"id":133035,"title":"Es","original_title":"Es","release_date":"1966-03-17","popularity":0.76,"department":"Directing","job":"Director"},
                |{"id":133036,"title":"Chapeau Claque","original_title":"Chapeau Claque","release_date":"1974-01-01","popularity":0.5,"department":"Writing","job":"Screenplay"}]}""".stripMargin))
    val unread  = new java.util.concurrent.atomic.AtomicLong()
    val lookups = new StoredTmdbLookups(w.store, language, UnansweredTmdbLookups, new ObservationReads, n => { unread.addAndGet(n); () })
    val query   = CandidateQuery.Director("Ulrich Schamoni")
    lookups.fetch(AnswerSource.Questions(searches = Seq(query))).searches(query).answered.map(_.map(_.tmdbId)) shouldBe Some(Seq(133035))
    unread.get shouldBe 1                                                     // the written film's hit
  }

  // A question is read from the change feed's position its round began at: a filing between the round's batched store
  // read and the question's answer (another region's live ask, on another thread) wakes it, as it read the older content;
  // a filing before the round, whoever filed it, it read (the owner, 2026-12-05: only "already seen" excuses a wake).
  it should "file every document a question read under that question, read from the round's start" in {
    val w       = new World
    val text    = "Lalka"
    w.normalizer.filed("GET", s"https://api.themoviedb.org/3/search/movie?language=$language&include_adult=false&query=$text",
      Success("""{"results":[{"id":101,"title":"Lalka","original_title":"Lalka","release_date":"2025-01-01","popularity":5.0}]}"""))
    val reads   = new ObservationReads
    val query   = CandidateQuery.Title(text)
    val before  = reads.changed()                                       // filed before the round: its read observed it
    new StoredTmdbLookups(w.store, language, UnansweredTmdbLookups, reads).fetch(AnswerSource.Questions(searches = Seq(query)))
    val searchKey = TmdbStore.keyOf(TmdbKind.Query, TmdbStore.questionId(language, query))
    reads.changedBy(Seq(searchKey)).queries shouldBe Set(query)
    reads.changedBy(Seq(TmdbStore.keyOf(TmdbKind.Film, "101"))).queries shouldBe Set(query)
    reads.changedBy(Map(searchKey -> reads.changed())).queries shouldBe Set(query)
    reads.changedBy(Map(searchKey -> before)).queries shouldBe empty
  }

  /** A title credit's walk — its suggestions, the director's person search, his people, their films — is read in the
   *  prefetch's batches, as a director question's is: each document read on its own was a round-trip per walk. */
  it should "be read in the prefetch's batches, nothing left to read one document at a time" in {
    val w    = new World
    schamoni(w)
    val (gets, store) = w.countingStore()
    val lookups = new StoredTmdbLookups(store, language, UnansweredTmdbLookups, new ObservationReads)
    val query   = CandidateQuery.TitleCredit("ES (ULRICH SCHAMONI)")
    lookups.prefetch(Seq(query), Nil, Nil)
    val prefetched = gets.get
    lookups.candidates(query).answered.map(_.map(_.tmdbId)) shouldBe Some(Seq(133035))
    gets.get shouldBe prefetched
  }

  /** A suggestions document filed before the store kept the suggested directors holds no `directors`: no answer to the
   *  credit's question, so it is asked live once — which files them — and answered from the store from then on. */
  it should "ask once more, live, for suggestions filed before the directors were kept" in {
    val w = new World
    schamoni(w)
    val id  = TmdbStore.imdbSuggestionsId("ES (ULRICH SCHAMONI)")
    val old = w.docs.get(TmdbKind.Query, Seq(id))(id).clone()
    old.remove("directors")
    w.docs.put(TmdbKind.Query, Seq(id -> old))
    val query = CandidateQuery.TitleCredit("ES (ULRICH SCHAMONI)")
    w.lookups.candidates(query) shouldBe Answer.Unknown
    val asked = new java.util.concurrent.atomic.AtomicInteger()
    val live = new IdentityLookups {
      def hasDetail(listing: Listing): Boolean = false
      def detail(listing: Listing): Answer[Option[DetailFacts]] = Answer.Known(None)
      def candidates(q: CandidateQuery): Answer[Seq[Hit]] = { asked.incrementAndGet(); schamoni(w); w.lookups.candidates(q) }
      def film(tmdbId: Int): Answer[Option[Film]] = Answer.Known(None)
    }
    val lookups = new StoredFirstLookups(w.lookups, _ => live, w.clock)
    lookups.candidates(query).answered.map(_.map(_.tmdbId)) shouldBe Some(Seq(133035))
    lookups.candidates(query).answered.map(_.map(_.tmdbId)) shouldBe Some(Seq(133035))
    asked.get shouldBe 1
  }

  /** A prefetch that found a document absent holds nothing of it: the live ask files it moments later, and an ask
   *  served the absence again would decide on a gap the store has already filled. */
  "the store's lookups" should "read a document a prefetch found absent again, once it is filed" in {
    val w      = new World
    val stored = w.lookups
    val query  = CandidateQuery.Title("Lalka")
    stored.prefetch(Seq(query), Nil, Nil)
    stored.candidates(query) shouldBe Answer.Unknown
    lalka(popularity = 12.4).foreach { case (u, b) => w.normalizer.filed("GET", u, Success(b)) }
    stored.candidates(query).answered.map(_.map(_.tmdbId)) shouldBe Some(Seq(2, 1))
  }

  /** A film is filed one partial response at a time, and a drain can fall between the two: its prefetch holds the film
   *  with its localized response only, which is no record yet. The live ask then files the English one -- and the model
   *  read the record again from what the prefetch held, still none, while the filing, the asker's own, woke no one: the
   *  record stayed a gap for good, re-filed unchanged by every fill round (Main #2712, #2716, #2717: Odeon Cabot Circus's
   *  "The Hunger Games: Catching Fire (2026)" took Sunrise on the Reaping, its 2013 film's record never read). */
  it should "read a film the prefetch held without a record again, once its other response is filed" in {
    val w      = new World
    val stored = w.lookups
    w.normalizer.filed("GET", url("credits,release_dates", language), Success(local()))
    stored.prefetch(Nil, Seq(film), Nil)
    stored.film(film) shouldBe Answer.Unknown
    w.normalizer.filed("GET", url("alternative_titles", "en-US"), Success(english))
    stored.film(film).answered.flatten.map(_.title) shouldBe Some("Mulholland Drive")
  }

  /** One instance of the store's lookups is asked from two threads: the live agreement stage's, its apply on the
   *  projection's thread and `questionsOf` on the model's input gate. A release on one -- the next prefetch, or
   *  `prefetchAnswered` -- used to CLEAR the maps the other's prefetch was loading, so a document it held a moment
   *  before was gone when it read it back: worker-uk's drain threw a NullPointerException out of `load` and the model
   *  rebuilt from its store (2026-11-16, Sentry KINOWO-35). Here: an IMDb question and an IMDb-titled one of a title
   *  hold its suggestions' finds, then load IMDb's titles of them beside those finds -- and the other thread lets go
   *  while that read is out. */
  it should "finish a prefetch that another thread's release lands in the middle of, and answer as the store holds it" in {
    val w     = new World
    val title = "Camino dla opornych"
    w.normalizer.filed("GET", services.enrichment.ImdbClient.suggestionUrl(title),
      Success(FixtureFile.resource("fixtures/imdb/suggestion_camino_dla_opornych.json")))
    val reading = new java.util.concurrent.CountDownLatch(1)
    val proceed = new java.util.concurrent.CountDownLatch(1)
    val paused  = new java.util.concurrent.atomic.AtomicBoolean(true)
    val docs = new TmdbDocuments {
      def get(kind: TmdbKind, ids: Seq[String]) = {
        if (ids.exists(_.startsWith("imdbtitles|")) && paused.getAndSet(false)) {
          reading.countDown()
          proceed.await(SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS) shouldBe true
        }
        w.docs.get(kind, ids)
      }
      def put(kind: TmdbKind, d: Seq[(String, org.bson.BsonDocument)]) = w.docs.put(kind, d)
    }
    val lookups  = new StoredTmdbLookups(new TmdbStore(docs, w.clock), language, UnansweredTmdbLookups, new ObservationReads)
    val queries  = Seq(CandidateQuery.Imdb(title), CandidateQuery.ImdbTitled(title))
    val outcome  = new java.util.concurrent.atomic.AtomicReference[scala.util.Try[Unit]]()
    // A raw thread: the case races or blocks this thread against the test's own, and needs its handle (join, state, interrupt).
    val prefetch = Thread.ofPlatform().unstarted(() => outcome.set(scala.util.Try(lookups.prefetch(queries, Nil, Nil))))
    prefetch.start()
    reading.await(SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS) shouldBe true
    lookups.prefetchAnswered() // the other thread's release, while the prefetch's read is out
    proceed.countDown()
    prefetch.join(SpecTimeouts.Io.toMillis)
    outcome.get shouldBe Success(())
    queries.map(lookups.candidates) shouldBe queries.map(w.lookups.candidates)
  }

  /** A gap asked live is answered as the store now holds it -- popularity to its bucket -- not as TMDB stated it: the
   *  take-up decided on raw popularity and its first drain on the bucket, so every boot resolved twice, on two inputs. */
  "a gap the model asks live" should "be answered as the store holds what that ask filed" in {
    val w       = new World
    val live    = new LiveTmdb(w, popularity = 12.4)
    val lookups = new StoredFirstLookups(w.lookups, _ => live, w.clock)
    lookups.candidates(CandidateQuery.Title("Lalka")).answered.map(_.map(_.popularity)) shouldBe
      Some(Seq(PopularityBucket.rounded(12.4), PopularityBucket.rounded(3.5)))
  }

  /** A hermetic convergence boot starts on an empty store: every question is a gap, asked live, its answer filed -- and
   *  each filing announced. Its first drain re-resolved every family the take-up had just resolved (104 of 104 on the
   *  Germany sample, 2026-10-14; ~38 s of a Germany boot). A filing wakes the questions that read the document before
   *  it was filed, never the one that filed it and has read it since. */
  "a take-up that fills its own gaps live" should "decide once, and leave its first drain nothing to resolve again" in {
    import models.{Movie, CinemaMovie, Multikino, Showtime}
    val w        = new World
    val reads    = new ObservationReads
    val titles   = services.movies.SingleCountryNormalizer.titleNormalizer
    val listings = Listing.distinct(Listing.all(Seq(Multikino -> Seq(CinemaMovie(Movie("Lalka", releaseYear = Some(2025)), Multikino, None,
      Some("Multikino/Lalka"), None, Nil, Nil, Seq(Showtime(java.time.LocalDateTime.of(2026, 10, 1, 18, 0), None))))), titles))
    val live = new LiveTmdb(w, popularity = 12.4)
    val (service, model) = modelOver(w, reads, listings, new StoredFirstLookups(new StoredTmdbLookups(w.store, language,
        UnansweredTmdbLookups, reads), _ => live, w.clock))
    service.takeUp()
    model().decisions.flatMap(_.film) shouldBe Seq(2)
    service.drain().map(_.familiesResolved).getOrElse(0) shouldBe 0
  }

  /** Two gaps of one round naming one film ("Lalka" and "The Doll", both naming films 1 and 2): the first live ask files
   *  the films, the second reads them back after that filing. Each answer the round hands the model was read after
   *  every filing of the round, so no filing of the round wakes a question of it. */
  "a round whose gaps' live asks file what each other reads" should "leave its first drain nothing to resolve again" in {
    import models.{Movie, CinemaMovie, Multikino, CinemaCity, Showtime}
    val w        = new World
    val reads    = new ObservationReads
    val titles   = services.movies.SingleCountryNormalizer.titleNormalizer
    def showing(title: String, cinema: models.Cinema) = cinema -> Seq(CinemaMovie(Movie(title, releaseYear = Some(2025)), cinema, None,
      Some(s"${cinema.displayName}/$title"), None, Nil, Nil, Seq(Showtime(java.time.LocalDateTime.of(2026, 10, 1, 18, 0), None))))
    val listings = Listing.distinct(Listing.all(Seq(showing("Lalka", Multikino), showing("The Doll", CinemaCity)), titles))
    val (results, records) = (lalka(12.4).head._2, lalka(12.4).tail)
    val live = new LiveTmdb(w, popularity = 12.4) {
      override def candidates(query: CandidateQuery): Answer[Seq[Hit]] = query match {
        case CandidateQuery.Title(text) if Set("Lalka", "The Doll")(text) =>
          w.normalizer.filed("GET", s"https://api.themoviedb.org/3/search/movie?language=$language&include_adult=false&query=${java.net.URLEncoder.encode(text, "UTF-8")}",
            Success(results))
          records.foreach { case (u, b) => w.normalizer.filed("GET", u, Success(b)) }
          w.lookups.candidates(query)
        case _ => Answer.Known(Nil)
      }
    }
    val (service, model) = modelOver(w, reads, listings, new StoredFirstLookups(new StoredTmdbLookups(w.store, language,
        UnansweredTmdbLookups, reads), _ => live, w.clock))
    service.takeUp()
    model().decisions.flatMap(_.film).distinct shouldBe Seq(2)
    service.drain().map(_.familiesResolved).getOrElse(0) shouldBe 0
  }

  /** A take-up asks tens of thousands of questions. Each read one document at a time — its search,
   *  then every film it names — as its own round-trip: 40.5k asks took 21 s of a UK restore's 28 s
   *  in production, against a fraction of a second for the same documents read in batches. The
   *  prefetch the model's lookups run must reach the store's own batched prefetch. */
  "a fetch through the model's lookups" should "read the store in a few batches, not a round-trip per document" in {
    val w     = new World
    val (gets, store) = w.countingStore()
    val titles = (1 to 30).map(i => s"Film $i")
    titles.zipWithIndex.foreach { case (text, i) =>
      w.normalizer.filed("GET", s"https://api.themoviedb.org/3/search/movie?language=$language&include_adult=false&query=${java.net.URLEncoder.encode(text, "UTF-8")}",
        Success(s"""{"results":[{"id":${100 + i},"title":"$text","original_title":"$text","release_date":"2020-01-01","popularity":5.0},
                   |{"id":${200 + i},"title":"$text","original_title":"$text","release_date":"1990-01-01","popularity":1.0}]}""".stripMargin))
    }
    val reads   = new ObservationReads
    val lookups = new TrackedLookups(new StoredTmdbLookups(store, language, UnansweredTmdbLookups, reads), reads)
    val queries = titles.map(CandidateQuery.Title(_))

    val fetched = lookups.fetch(AnswerSource.Questions(searches = queries)).searches
    queries.map(fetched).map(_.answered.map(_.map(_.tmdbId).toSet)) shouldBe
      titles.indices.map(i => Some(Set(100 + i, 200 + i)))
    gets.get should be <= 4
    unreadOf(store, queries) shouldBe 0                                       // every document fetched, an answer read
  }

  private def unreadOf(store: TmdbStore, queries: Seq[CandidateQuery]): Long = {
    val unread = new java.util.concurrent.atomic.AtomicLong()
    new StoredTmdbLookups(store, language, UnansweredTmdbLookups, new ObservationReads, n => { unread.addAndGet(n); () })
      .fetch(AnswerSource.Questions(searches = queries))
    unread.get
  }

  /** …and holds the documents no longer than the asks that read them. Kept until the next
   *  round, a slice's searches and every film they name sat in the heap through the slice's
   *  whole build and the resolves after it — UK's take-up then spent 72% of its time in full GCs. */
  it should "drop the documents it fetched once the round's own asks are answered" in {
    val w       = new World
    val titles  = (1 to 5).map(i => s"Film $i")
    titles.zipWithIndex.foreach { case (text, i) =>
      w.normalizer.filed("GET", s"https://api.themoviedb.org/3/search/movie?language=$language&include_adult=false&query=${java.net.URLEncoder.encode(text, "UTF-8")}",
        Success(s"""{"results":[{"id":${100 + i},"title":"$text","original_title":"$text","release_date":"2020-01-01","popularity":5.0}]}"""))
    }
    val (gets, store) = w.countingStore()
    val reads   = new ObservationReads
    val stored  = new StoredTmdbLookups(store, language, UnansweredTmdbLookups, reads)
    val lookups = new TrackedLookups(stored, reads)
    val queries = titles.map(CandidateQuery.Title(_))

    lookups.fetch(AnswerSource.Questions(searches = queries))
    // Each ask the store's lookups answer again reads the store again: nothing the fetch read is held.
    queries.foreach { query =>
      gets.set(0)
      stored.candidates(query)
      withClue(s"the store reads that answer $query again: ")(gets.get should be > 0)
    }
    queries.map(lookups.candidates).map(_.answered.map(_.map(_.tmdbId))) shouldBe titles.indices.map(i => Some(Seq(100 + i)))
  }

  /** A film document carries the two partial responses its record was parsed from beside the
   *  record: ~650 of ~1,000 bytes that no answer reads. A take-up fetched and decoded them for every
   *  film it named — UK's store batches took 12.4 s of a 21 s context. Answers read only what they use. */
  "the model's lookups" should "read a film's answer fields, of its partial responses only the IMDb id and the runtime" in {
    val w = new World
    val observed = new NormalizingHttpFetch(new FakeHttpFetch("08-06-2026", strict = true), w.normalizer)
    new HttpTmdbClient(observed, apiKey = Some(settings.TmdbApiKey("k"))).identityRecord(film) shouldBe defined
    val wholeFilmReads = new java.util.concurrent.atomic.AtomicInteger()
    val docs = readingThrough(w.docs)(kind => if (kind == TmdbKind.Film) { wholeFilmReads.incrementAndGet(); () })
    val lookups = new StoredTmdbLookups(new TmdbStore(docs, w.clock), language, UnansweredTmdbLookups, new ObservationReads)
    lookups.prefetch(Nil, Seq(film), Nil)
    lookups.film(film) shouldBe w.lookups.film(film)
    lookups.film(film).answered.flatten shouldBe defined
    wholeFilmReads.get shouldBe 0
    val answer = w.docs.answers(TmdbKind.Film, Seq(film.toString))(film.toString)
    Seq("local", "english").flatMap(partial => Option(answer.get(partial))).flatMap(_.asDocument.keySet.asScala).toSet shouldBe Set("imdb_id", "runtime")
  }

  // A family weighs each of its listings against the films a prefetch holds: decoded afresh for each, every copy worked
  // its titles, tokens and credits out again (worker-pl's identity model, JFR 2026-10-05).
  "a film the prefetch holds" should "be one record object for the prefetch, the same record, and let go with it" in {
    val w = new World
    val observed = new NormalizingHttpFetch(new FakeHttpFetch("08-06-2026", strict = true), w.normalizer)
    new HttpTmdbClient(observed, apiKey = Some(settings.TmdbApiKey("k"))).identityRecord(film) shouldBe defined
    // untracked: naming each ask's reads to an index is the tracking's own cost (TrackedLookups' before the batch
    // adapter, the same per ask), not the record's
    val lookups = new StoredTmdbLookups(w.store, language, UnansweredTmdbLookups, ObservationReads.Untracked)
    lookups.prefetch(Nil, Seq(film), Nil)
    val first = lookups.film(film).answered.flatten.get
    lookups.film(film).answered.flatten.get should be theSameInstanceAs first
    first shouldBe w.lookups.film(film).answered.flatten.get
    // The first run of the measured block links its lambda and loads its classes, ~38k of one-time allocation (a cold
    // 100 asks measured 56k, a second 18k) that varies with what the suite has already loaded: run it once unmeasured.
    def hundredAsks() = (1 to 100).foreach(_ => lookups.film(film))
    hundredAsks()
    val (_, bytes) = tools.ThreadAllocation.of(hundredAsks())
    withClue(s"$bytes bytes for 100 asks: ")(bytes should be < 30000L)   // was 239,216 (a record decoded per ask); 18,448 once linked
    lookups.prefetchAnswered()
    lookups.film(film).answered.flatten.get should not be theSameInstanceAs(first)
  }

  /** The Met's "Samson et Dalila" relay as TMDB's localized record states it (recorded 2026-10-05:
   *  `/3/movie/1703624?language=pl-PL&append_to_response=credits,release_dates`), broadcast 5 December 2026. */
  private final class MetSamsonFetch extends tools.HttpFetch {
    val asked = mutable.ArrayBuffer.empty[String]
    override def get(url: String): String = {
      asked += url
      if (url.contains("/movie/1703624?language=pl-PL&append_to_response=credits,release_dates"))
        FixtureFile.resource("fixtures/tmdb/movie_1703624_met_samson_pl.json")
      else throw new HttpStatusException(404, "GET", url, None)
    }
    override def post(url: String, body: String, contentType: String): String = throw new HttpStatusException(404, "POST", url, None)
  }

  // prod 2026-10-05: 17,431 of PL's 18,562 film records were filed when the store cut a release date to its year, so the
  // broadcast take never read a stage relay's day. TMDB never dates a record by its year alone: such a record's day is
  // unknown — a gap the agreement asks TMDB again for — not "no day".
  "a film's record filed with its release year alone" should "have no day known, until TMDB's record read again files the day" in {
    val w   = new World
    val met = 1703624
    val recorded = FixtureFile.resource("fixtures/tmdb/movie_1703624_met_samson_pl.json")
    val yearOnly = minimalOf(recorded).as[play.api.libs.json.JsObject] + ("release_date" -> play.api.libs.json.JsString("2026"))
    w.store.filmPartial(met, TmdbStore.Partial.Local, yearOnly)
    w.store.filmPartial(met, TmdbStore.Partial.English, minimalOf(s"""{"id":$met,"title":"The Metropolitan Opera 2026/27: Samson et Dalila","release_date":"2026-12-05","alternative_titles":{"titles":[]}}"""))
    w.lookups.film(met).answered.flatten.map(_.year) shouldBe Some(Some(2026))
    w.lookups.releaseDay(met) shouldBe Answer.Unknown
    val fetch = new MetSamsonFetch
    new HttpTmdbClient(new NormalizingHttpFetch(fetch, w.normalizer), apiKey = Some(settings.TmdbApiKey("k")),
      language = java.util.Locale.forLanguageTag(language)).readRecordAgain(met)
    fetch.asked should have size 1   // the localized record alone: no poster, no English partial
    w.lookups.releaseDay(met) shouldBe Answer.Known(Some(java.time.LocalDate.of(2026, 12, 5)))
    w.changed should contain (TmdbStore.keyOf(TmdbKind.Film, met.toString))
    // a record TMDB itself dates by no day is known to have none
    w.store.filmPartial(met, TmdbStore.Partial.Local, minimalOf(recorded).as[play.api.libs.json.JsObject] + ("release_date" -> play.api.libs.json.JsString("")))
    w.lookups.releaseDay(met) shouldBe Answer.Known(None)
  }

  // The agreement stage reads the model's lookups (`WorkerWiring.cutoverLookups`), the store asked first: a release day
  // off the record alone there read a year-only record as dated by no day, and the broadcast take never waited for it.
  "a film's record filed with its release year alone, read store-first" should "have no day known either" in {
    val w   = new World
    val met = 1703624
    val recorded = FixtureFile.resource("fixtures/tmdb/movie_1703624_met_samson_pl.json")
    w.store.filmPartial(met, TmdbStore.Partial.Local, minimalOf(recorded).as[play.api.libs.json.JsObject] + ("release_date" -> play.api.libs.json.JsString("2026")))
    w.store.filmPartial(met, TmdbStore.Partial.English, minimalOf(s"""{"id":$met,"title":"The Metropolitan Opera 2026/27: Samson et Dalila","release_date":"2026-12-05","alternative_titles":{"titles":[]}}"""))
    val live    = new LiveTmdb(w, popularity = 12.4)
    val lookups = new StoredFirstLookups(w.lookups, _ => live, w.clock)
    lookups.releaseDay(met) shouldBe Answer.Unknown
    w.store.filmPartial(met, TmdbStore.Partial.Local, minimalOf(recorded))
    lookups.releaseDay(met) shouldBe w.lookups.releaseDay(met)
    lookups.releaseDay(met).answered.flatten should not be empty
  }

  // A record filed before records carried IMDb's number holds none; the answer still names it, off the partials'
  // `imdb_id` — the number a no-match's lean is compared with a card's carried IMDb id by.
  "a film's record filed without its IMDb number" should "still answer with the number its responses name" in {
    val w = new World
    val observed = new NormalizingHttpFetch(new FakeHttpFetch("08-06-2026", strict = true), w.normalizer)
    new HttpTmdbClient(observed, apiKey = Some(settings.TmdbApiKey("k"))).identityRecord(film) shouldBe defined
    w.lookups.film(film).answered.flatten.map(_.imdbNumber) shouldBe Some(166924)
    val filed = w.docs.get(TmdbKind.Film, Seq(film.toString))(film.toString)
    filed.getDocument("record").remove("imdbNumber")
    w.docs.put(TmdbKind.Film, Seq(film.toString -> filed))
    w.docs.get(TmdbKind.Film, Seq(film.toString))(film.toString).getDocument("record").containsKey("imdbNumber") shouldBe false
    w.lookups.film(film).answered.flatten.map(_.imdbNumber) shouldBe Some(166924)
  }

  // "Once Upon a Time in America": TMDB states 229 minutes in pl-PL, 139 (the US theatrical cut) in en-US. A listing running as
  // either cut runs as the film, so the answer carries both — also for a record filed before records carried the other.
  "a film's record" should "answer every runtime its translations state, also when filed before records carried them" in {
    val w = new World
    val onceUpon = 311
    def recorded(name: String) = FixtureFile.resource(s"fixtures/tmdb/$name")
    w.store.filmPartial(onceUpon, TmdbStore.Partial.Local, minimalOf(recorded("movie_311_pl.json")))
    w.store.filmPartial(onceUpon, TmdbStore.Partial.English, minimalOf(recorded("movie_311_en.json")))
    w.lookups.film(onceUpon).answered.flatten.map(_.runtimes) shouldBe Some(Seq(229, 139))
    val filed = w.docs.get(TmdbKind.Film, Seq(onceUpon.toString))(onceUpon.toString)
    filed.getDocument("record").remove("alternativeRuntimes")
    w.docs.put(TmdbKind.Film, Seq(onceUpon.toString -> filed))
    w.lookups.film(onceUpon).answered.flatten.map(_.runtimes) shouldBe Some(Seq(229, 139))
  }

  // A showing subtitled into a language asks whether that language is the film's own: TMDB's original language must
  // survive the cut-down record the store files, and the record read back (its cast: "keep its top-billed cast" below).
  "a film's record" should "keep its original language as filed" in {
    val w = new World
    val onceUpon = 311
    def recorded(name: String) = FixtureFile.resource(s"fixtures/tmdb/$name")
    w.store.filmPartial(onceUpon, TmdbStore.Partial.Local, minimalOf(recorded("movie_311_pl.json")))
    w.store.filmPartial(onceUpon, TmdbStore.Partial.English, minimalOf(recorded("movie_311_en.json")))
    w.lookups.film(onceUpon).answered.flatten.flatMap(_.originalLanguage) shouldBe Some("en")
  }

  // The cast evidence asks whether a candidate's cast is a voice cast (Animation) or its contributors' (Documentary): TMDB's
  // genre ids must survive the cut-down record the store files, and the record read back.
  "a film's record" should "keep its genres as filed" in {
    val w = new World
    val onceUpon = 311
    def recorded(name: String) = FixtureFile.resource(s"fixtures/tmdb/$name")
    w.store.filmPartial(onceUpon, TmdbStore.Partial.Local, minimalOf(recorded("movie_311_pl.json")))
    w.store.filmPartial(onceUpon, TmdbStore.Partial.English, minimalOf(recorded("movie_311_en.json")))
    val film = w.lookups.film(onceUpon).answered.flatten
    film.map(_.genreIds) shouldBe Some(Set(18, 80))   // Drama, Crime
    film.exists(_.hasGenre(16)) shouldBe false
  }

  // "Frauen bildet Banden" (DE Museum-Lichtspiele Tübingen bills it "- Eine Spurensuche zur Geschichte der Roten Zora"): TMDB's
  // de-DE tagline is the subtitle a venue bills beside the title, which a filed record must carry for billedBeside to read.
  "a film's record" should "carry its tagline as filed" in {
    val w = new World
    val banden = 627671
    def recorded(name: String) = FixtureFile.resource(s"fixtures/tmdb/$name")
    w.store.filmPartial(banden, TmdbStore.Partial.Local, minimalOf(recorded("movie-627671-de.json")))
    w.store.filmPartial(banden, TmdbStore.Partial.English, minimalOf(recorded("movie-627671-en.json")))
    w.lookups.film(banden).answered.flatten.map(_.taglineKey) shouldBe
      Some(Film.taglineKeyOf("Eine Spurensuche zur Geschichte der Roten Zora"))
  }

  // The release veto asks one question of a film's release dates: does TMDB date a release of it in the venue's country?
  // The store files the answer to that alone — the countries, never the dates — off the localized response it already reads.
  "a film's record filed from its localized response" should "know which countries TMDB dates a release of it in" in {
    val w    = new World
    val film = 56669   // "Obcy w domu" (1989), pl-PL `…?append_to_response=credits,release_dates`
    val recorded = FixtureFile.resource("fixtures/tmdb/movie-56669-credits-pl.json")
    val filed = minimalOf(recorded)
    (filed \ TmdbFilmRecord.ReleaseCountries).asOpt[String] shouldBe Some("FRGBJPUS")
    (filed \ "release_dates").toOption shouldBe None
    w.store.filmPartial(film, TmdbStore.Partial.Local, filed)
    w.store.filmPartial(film, TmdbStore.Partial.English, minimalOf(s"""{"id":$film,"title":"Hider in the House","release_date":"1989-05-13","alternative_titles":{"titles":[]}}"""))
    val record = w.lookups.film(film).answered.flatten.get
    record.releasedIn("US") shouldBe Some(true)
    record.releasedIn("PL") shouldBe Some(false)
    // a record whose release dates TMDB was not asked for knows nothing of them
    TmdbFilmRecord.parse(Seq(play.api.libs.json.Json.parse(s"""{"id":$film,"title":"Obcy w domu","credits":{"crew":[]}}"""))).get._1.releasedIn("PL") shouldBe None
  }

  // The certificate guard (`Certificates.below`) reads the certificate TMDB records for a film in the venue's country: the
  // store keeps the least restrictive one per country a rating scale is read for, off the localized response it files.
  "a film's record filed from its localized response" should "keep the certificates TMDB records where a rating scale is read" in {
    val w    = new World
    val film = 1339713   // Curry Barker's "Obsession" (2026), en-GB `…?append_to_response=credits,release_dates`, recording 38713274617
    val recorded = FixtureFile.resource("fixtures/tmdb/movie_1339713_obsession_gb.json")
    val filed = minimalOf(recorded)
    (filed \ TmdbFilmRecord.CertificatesField).asOpt[String] shouldBe Some("DE=16,ES=18,GB=18,US=R")
    w.store.filmPartial(film, TmdbStore.Partial.Local, filed)
    w.store.filmPartial(film, TmdbStore.Partial.English, minimalOf(s"""{"id":$film,"title":"Obsession","release_date":"2026-05-13","alternative_titles":{"titles":[]}}"""))
    w.lookups.film(film).answered.flatten.flatMap(_.certificates) shouldBe Some("DE=16,ES=18,GB=18,US=R")
  }

  // The cast evidence (`CastEvidence`) reads a candidate's top-billed cast: the store keeps its names, in billing order,
  // off the localized response it already files — and a response filed before it did knows none, rather than "no cast".
  "a film's record filed from its localized response" should "keep its top-billed cast, and know none where it was filed without" in {
    val w    = new World
    val film = 56669   // "Obcy w domu" (1989): 24 credited, Gary Busey billed first
    val recorded = FixtureFile.resource("fixtures/tmdb/movie-56669-credits-pl.json")
    val filed = minimalOf(recorded)
    w.store.filmPartial(film, TmdbStore.Partial.Local, filed)
    w.store.filmPartial(film, TmdbStore.Partial.English, minimalOf(s"""{"id":$film,"title":"Hider in the House","release_date":"1989-05-13","alternative_titles":{"titles":[]}}"""))
    w.lookups.cast(film) shouldBe Answer.Known(Some(Seq("Gary Busey", "Mimi Rogers", "Michael McKean", "Candace Hutson", "Kurt Christopher Kinder",
      "Elizabeth Ruscio", "Bruce Glover", "Leonard Termo", "Peter Henry Schroeder", "Chuck Lafont")))
    // names only: the store files no character, profile or credit id of them
    (filed \ "credits" \ "cast").as[Seq[play.api.libs.json.JsObject]].map(_.keys) should contain only Set("name")
    // filed as the store cut it before it kept the cast: the cast is not known
    val castless = filed.as[play.api.libs.json.JsObject] + ("credits" -> play.api.libs.json.Json.obj("crew" -> (filed \ "credits" \ "crew").get))
    w.store.filmPartial(film, TmdbStore.Partial.Local, castless)
    w.lookups.cast(film) shouldBe Answer.Known(None)
    w.lookups.cast(film + 1) shouldBe Answer.Unknown
  }

  // The synopsis evidence (`agreement.SynopsisEvidence`) reads the words a candidate's overviews capitalise: the store keeps
  // their hashes off both responses it already files, never the text — and responses filed before it did know none.
  "a film's record filed from its two responses" should "keep the words its overviews capitalise, never their text" in {
    val w    = new World
    val film = 577285   // "Binti" (2019): no Polish overview, an English one naming Belgium and Elias
    w.store.filmPartial(film, TmdbStore.Partial.Local, minimalOf(s"""{"id":$film,"title":"Binti","overview":"","credits":{"crew":[]}}"""))
    w.store.filmPartial(film, TmdbStore.Partial.English, minimalOf(s"""{"id":$film,"title":"Binti","alternative_titles":{"titles":[]},
      |"overview":"Binti meets Elias and befriends her, so they can stay in Belgium."}""".stripMargin))
    w.lookups.overview(film) shouldBe Answer.Known(Some(ProseWords.ofDescription(Seq("Binti meets Elias and befriends her, so they can stay in Belgium."))))
    w.docs.get(TmdbKind.Film, Seq(film.toString))(film.toString).toJson should not include "befriends"
    // filed as the store cut them before it kept the words: not known
    w.store.filmPartial(film, TmdbStore.Partial.Local, play.api.libs.json.Json.obj("title" -> "Binti", "credits" -> play.api.libs.json.Json.obj("crew" -> play.api.libs.json.Json.arr())))
    w.store.filmPartial(film, TmdbStore.Partial.English, play.api.libs.json.Json.obj("title" -> "Binti"))
    w.lookups.overview(film) shouldBe Answer.Known(None)
    w.lookups.overview(film + 1) shouldBe Answer.Unknown
  }

  /** `docs`, with `onGet` run before each whole-document read — the read every write's compare makes. */
  private def readingThrough(docs: TmdbDocuments)(onGet: TmdbKind => Unit): TmdbDocuments = new TmdbDocuments {
    def get(kind: TmdbKind, ids: Seq[String]) = { onGet(kind); docs.get(kind, ids) }
    def put(kind: TmdbKind, d: Seq[(String, org.bson.BsonDocument)]) = docs.put(kind, d)
    override def answers(kind: TmdbKind, ids: Seq[String]) = docs.answers(kind, ids)
  }

  /** Run `writes` on threads of their own, all at once, and wait for every one — failing with the first that threw. */
  private def atOnce(writes: Seq[() => Unit]): Unit = {
    SpecPool.using(writes.size) { pool =>
      writes.map(write => pool.submit[Unit](() => write())).foreach(_.get(SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS))
    }
  }

  private def minimalOf(body: String): play.api.libs.json.JsValue = TmdbNormalizer.minimal(play.api.libs.json.Json.parse(body))

  /** A take-up of an empty store files every film it names through these writes, from 64 prefetch
   *  threads: one store-wide lock held across each write's read and write round-trips made them one
   *  at a time — the US convergence leg's take-up spent 138 s filing 40,950 film records serially. */
  "writes to different documents" should "not wait for each other" in {
    val w        = new World
    val bothRead = new java.util.concurrent.CyclicBarrier(2)
    // Each write's read waits for the other's: under one store-wide lock the second never arrives.
    val store = new TmdbStore(readingThrough(w.docs)(_ => { bothRead.await(SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS); () }), w.clock)
    atOnce(Seq(film, film + 1).map(id => () => store.filmPartial(id, TmdbStore.Partial.Local, minimalOf(local()))))
    w.docs.get(TmdbKind.Film, Seq(film.toString, (film + 1).toString)).keySet shouldBe Set(film.toString, (film + 1).toString)
  }

  "a film's two partial responses" should "both land when they arrive at once" in {
    val w     = new World
    // Widen the window between a write's read and its write, where an unguarded pair loses one partial.
    val store = new TmdbStore(readingThrough(w.docs)(_ => Thread.sleep(50)), w.clock)
    atOnce(Seq(TmdbStore.Partial.Local -> local(), TmdbStore.Partial.English -> english)
      .map { case (partial, body) => () => store.filmPartial(film, partial, minimalOf(body)) })
    w.docs.get(TmdbKind.Film, Seq(film.toString))(film.toString).keySet should contain allOf ("local", "english", "record")
  }

  "the popularity bucket" should "be the measure's own, and give itself back from its representative" in {
    (-10 to 20).foreach(b => PopularityBucket.of(PopularityBucket.representative(b)) shouldBe b)
    PopularityBucket.of(0.0) shouldBe -10
    PopularityBucket.of(8.8983) shouldBe 3
    PopularityBucket.of(16.0) shouldBe 4
  }

  /** IMDb's suggestions for "Camino dla opornych", TMDB's find of their ids and IMDb's titles of each, as recorded. */
  private final class CaminoFetch extends tools.HttpFetch {
    val posted = mutable.ArrayBuffer.empty[String]
    override def get(url: String): String =
      if (url.startsWith(services.enrichment.ImdbClient.SuggestionBase)) FixtureFile.resource("fixtures/imdb/suggestion_camino_dla_opornych.json")
      else if (url.contains("/find/tt39814688")) FixtureFile.resource("fixtures/tmdb/find_compostelle_by_imdb_id.json")
      else throw new HttpStatusException(404, "GET", url, None)
    override def post(url: String, body: String, contentType: String): String = {
      posted += body
      services.enrichment.ImdbClient.titlesQueryId(body) match {
        case Some("tt39814688") => FixtureFile.resource("fixtures/imdb/akas_compostelle_polish_title.json")
        case other              => throw new HttpStatusException(404, "POST", s"$url $other", None)
      }
    }
  }

  "an IMDb-titled question" should "find the film IMDb lists under the title in another language, and read back from the store as asked live" in {
    // "Camino dla opornych" is tt39814688's Polish title on IMDb, which displays it as "Santiago: The Camino Therapy";
    // TMDB knows the film only as "Compostelle".
    val w        = new World
    val fetch    = new NormalizingHttpFetch(new CaminoFetch, w.normalizer)
    val live     = new TmdbIdentityLookups(new HttpTmdbClient(fetch, apiKey = Some(settings.TmdbApiKey("k"))),
      new services.enrichment.ImdbClient(fetch), Nil)
    val query    = CandidateQuery.ImdbTitled("Camino dla opornych")
    val answered = live.candidates(query)
    answered.answered.map(_.map(_.tmdbId)) shouldBe Some(Seq(1404604))
    w.lookups.candidates(query).answered.map(_.map(_.tmdbId)) shouldBe Some(Seq(1404604))
  }

  it should "be unknown to the store until IMDb's titles of a suggestion it does not display under the title are filed" in {
    val w = new World
    w.normalizer.filed("GET", services.enrichment.ImdbClient.suggestionUrl("Camino dla opornych"),
      Success(FixtureFile.resource("fixtures/imdb/suggestion_camino_dla_opornych.json")))
    w.lookups.candidates(CandidateQuery.ImdbTitled("Camino dla opornych")) shouldBe Answer.Unknown
  }

  /** IMDb's suggestions for "Snow Leopard", TMDB's finds of the two IMDb displays under that title (Pema Tseden's 2023
   *  film, which TMDB holds, and Lixing Wang's 2020 one, which it does not), IMDb's titles of the suggestions it displays
   *  otherwise, and IMDb's record of the 2020 film — as recorded 2026-10-04. */
  private class SnowLeopardFetch extends tools.HttpFetch {
    override def get(url: String): String =
      if (url.startsWith(services.enrichment.ImdbClient.SuggestionBase)) FixtureFile.resource("fixtures/imdb/suggestion_snow_leopard.json")
      else if (url.contains("/find/tt21223152")) FixtureFile.resource("fixtures/tmdb/find_snow_leopard_2023.json")
      else if (url.contains("/find/tt13920372")) FixtureFile.resource("fixtures/tmdb/find_snow_leopard_none.json")
      else throw new HttpStatusException(404, "GET", url, None)
    override def post(url: String, body: String, contentType: String): String =
      (services.enrichment.ImdbClient.titlesQueryId(body), services.enrichment.ImdbClient.identityRecordId(body)) match {
        case (Some(tt @ ("tt31034190" | "tt0077847")), _) => FixtureFile.resource(s"fixtures/imdb/akas_$tt.json")
        case (_, Some("tt13920372"))                      => FixtureFile.resource("fixtures/imdb/identity_record_snow_leopard.json")
        case other                                        => throw new HttpStatusException(404, "POST", s"$url $other", None)
      }
  }

  "a fallback question" should "offer only the film IMDb lists under the title that TMDB has no record of, read back from the store as asked live" in {
    val w     = new World
    val fetch = new NormalizingHttpFetch(new SnowLeopardFetch, w.normalizer)
    val live  = new TmdbIdentityLookups(new HttpTmdbClient(fetch, apiKey = Some(settings.TmdbApiKey("k"))),
      new services.enrichment.ImdbClient(fetch), Nil)
    val query = CandidateQuery.ImdbTitled("Snow Leopard")
    val wang  = FallbackIds.ofImdbId("tt13920372").get
    live.candidates(query).answered.map(_.map(hit => (hit.tmdbId, hit.year))) shouldBe Some(Seq((wang, Some(2020))))
    w.lookups.candidates(query) shouldBe live.candidates(query)
    val record = live.film(wang)
    record.answered.flatten.map(f => (f.title, f.year, f.directors, f.countries)) shouldBe
      Some(("Snow Leopard", Some(2020), Some(Seq("Lixing Wang")), Some(Seq("CN"))))
    w.lookups.film(wang) shouldBe record
  }

  it should "be unknown to the store until IMDb's record of the film is filed" in {
    val w     = new World
    val fetch = new NormalizingHttpFetch(new SnowLeopardFetch, w.normalizer)
    new TmdbIdentityLookups(new HttpTmdbClient(fetch, apiKey = Some(settings.TmdbApiKey("k"))),
      new services.enrichment.ImdbClient(fetch), Nil).candidates(CandidateQuery.ImdbTitled("Snow Leopard"))
    w.lookups.film(FallbackIds.ofImdbId("tt13920372").get) shouldBe Answer.Unknown
  }

  // IMDb answering 404 for a title's titles or record is IMDb having no such title: the live client reads it as no
  // titles / no record, an answer. The normalizer filed nothing for a failed POST, so the store said Unknown for ever
  // where the live lookup had answered — the hard clusters' "normalized store answers as the recorded responses" once
  // their re-recording held such 404s (hc-pl "2D", hc-uk "It (1990)").
  it should "read IMDb's 404 on a title's titles or record from the store as the live lookup reads it" in {
    val w     = new World
    val fetch = new NormalizingHttpFetch(new SnowLeopardFetch {
      override def post(url: String, body: String, contentType: String): String =
        throw new HttpStatusException(404, "POST", url, None)
    }, w.normalizer)
    val live  = new TmdbIdentityLookups(new HttpTmdbClient(fetch, apiKey = Some(settings.TmdbApiKey("k"))),
      new services.enrichment.ImdbClient(fetch), Nil)
    val query = CandidateQuery.ImdbTitled("Snow Leopard")
    val wang  = FallbackIds.ofImdbId("tt13920372").get
    val asked = live.candidates(query)
    asked.answered shouldBe defined
    w.lookups.candidates(query) shouldBe asked
    val record = live.film(wang)
    record shouldBe Answer.Known(None)
    w.lookups.film(wang) shouldBe record
  }

  "IMDb's films under a title" should "be none when one of them has no TMDB record: the one found is not the only one" in {
    TmdbIdentityLookups.titledHits(Seq(Seq(Hit(134673, "Renoir", None, Some(2012), 3.0)), Nil), Nil) shouldBe empty
    TmdbIdentityLookups.titledHits(Seq(Seq(Hit(1404604, "Compostelle", None, Some(2026), 2.0))), Nil).map(_.tmdbId) shouldBe Seq(1404604)
  }

  "A title's IMDb suggestions" should "be a gap to both questions they answer when their read met one" in {
    // The hard-cluster replay answers an unrecorded suggestion URL 404 — IMDb's own "no such title", an empty list —
    // and counts the miss. Read once for the IMDb-titled question and kept, the second question took the empty list
    // as IMDb's answer without the miss counted: the store, which files nothing for a miss, said Unknown.
    var misses = 0L
    val fetch  = new AnyMethodByUrlHttpFetch(url => { misses += 1; throw new HttpStatusException(404, "GET", url, None) })
    val live = new TmdbIdentityLookups(new HttpTmdbClient(fetch, apiKey = Some(settings.TmdbApiKey("k"))),
      new services.enrichment.ImdbClient(fetch), Nil, _root_.tools.RecordedCorpus.CountedGaps(() => misses))
    live.candidates(CandidateQuery.ImdbTitled("B-Movie")) shouldBe Answer.Unknown
    live.candidates(CandidateQuery.Imdb("B-Movie")) shouldBe Answer.Unknown
  }

  "A find of an IMDb id" should "name the first film it found, none when it found none, and be unknown until filed" in {
    val w = new World
    w.store.foundFirst("tt0166924") shouldBe None
    w.store.question(TmdbStore.findId("tt0166924"), Seq(Hit(film, "Mulholland Drive", None, Some(2001), 8.9), Hit(7, "Other", None, None, 1.0)))
    w.store.question(TmdbStore.findId("tt0000001"), Nil)
    w.store.foundFirst("tt0166924") shouldBe Some(Some(film))
    w.store.foundFirst("tt0000001") shouldBe Some(None)
  }

  "the store's lookups" should "leave a listing's venue page to their details, and number their films by TMDB id whatever details do" in {
    val pages = mutable.ArrayBuffer.empty[Listing]
    val details = new ForwardingIdentityLookups(UnansweredTmdbLookups) {
      override def hasDetail(listing: Listing): Boolean = true
      override def detail(listing: Listing): Answer[Option[DetailFacts]] = Answer.Failed
      override def numbersFilmsByTmdbId: Boolean = false
      override def prefetch(queries: Iterable[CandidateQuery], films: Iterable[Int], details: Iterable[Listing]): Unit = pages ++= details
    }
    val lookups = new StoredTmdbLookups(new World().store, language, details, new ObservationReads)
    val listing = Listing(models.KinoMuza, models.ListingKey.Published("Kino Muza", "Diuna", None, Nil), "Diuna", "Diuna", "Diuna", None, Nil,
      None, None, None)
    (lookups.hasDetail(listing), lookups.detail(listing), lookups.numbersFilmsByTmdbId) shouldBe ((true, Answer.Failed, true))
    lookups.prefetch(Nil, Nil, Seq(listing))
    pages.toSeq shouldBe Seq(listing)
  }
}

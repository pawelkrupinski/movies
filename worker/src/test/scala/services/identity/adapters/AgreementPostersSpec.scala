package services.identity
package adapters

import models.TmdbId
import services.identity.vocabulary.PosterQuestion

import services.agreementasks.{AgreementQuestions, HashedPoster, PosterAnswerStore, PosterHashing}
import services.tmdb.{FamilyAnswerStore, InMemoryTmdbDocuments, QuestionMemory, QuestionPolicies}
import tools.ScratchDirectories
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.sharecards.{PosterDownload, PosterFailure, VipsPosterShrinker}
import services.tasks.{HandlerOutcome, InMemoryTaskQueue}
import tools.MutableClock

import java.nio.file.{Files, Path, StandardCopyOption}
import java.time.Instant
import java.util.concurrent.atomic.AtomicInteger
import services.identity.vocabulary.{Answer, PosterAnswers, PosterHash, Question}
import services.identity.measures.PosterEvidence
import ratchets.testsupport.ThePoint.thePoint

/** The posters the agreement's poster evidence reads: hashed from the real images (recorded in
 *  `test/resources/fixtures/identity-posters`: Kino Patria's "Dyrygent" poster, and TMDB's `/images` answers and 185-wide
 *  prints for Provazník's 2025 "Broken Voices" and Wajda's 1980 "The Conductor"), filed and read back, and asked for on
 *  the queue. */
class AgreementPostersSpec extends AnyFlatSpec with Matchers with ScratchDirectories {
  private def asker(store: PosterAnswerStore, hashing: PosterHashing, filed: () => Unit = () => (),
                    memory: QuestionMemory = new QuestionMemory(new InMemoryTmdbDocuments, "pl-PL")) =
    AgreementAskers.over(new FamilyAnswerStore(new InMemoryTmdbDocuments, clock, feed = new services.tmdb.FiledAnswerFeed), clock)(posters = store, hashing = hashing, filed = filed,
      memory = memory)
  private def venueTask(attempts: Int = 1) = AgreementAskers.task(Question.Poster(PosterQuestion.Venue(patria)))(attempts)
  private def filmTask(tmdbId: Int)        = AgreementAskers.task(Question.Poster(PosterQuestion.Film(TmdbId(tmdbId))))()
  private val clock    = new MutableClock(Instant.parse("2026-10-05T00:00:00Z"))
  private val fixtures = Path.of("test", "resources", "fixtures", "identity-posters")
  private val patria   = "https://kinopatria.com/wp-content/uploads/2026/10/8232401.3-264x396_c.jpg"

  /** The recorded images by URL, each handed over as a copy (the hashing deletes what it is handed). */
  private final class Recorded(failure: Option[String] = None) extends PosterDownload {
    val fetched = new AtomicInteger
    def fetch(url: String): Either[String, Path] = failure.toLeft {
      fetched.incrementAndGet()
      val name = if url == patria then "venue-patria-dyrygent.jpg" else "tmdb-w185" + url.stripPrefix(PosterAnswers.FilmPosterBase).replace('/', '-')
      val copy = tempFile("poster-", ".img")
      Files.copy(fixtures.resolve(name), copy, StandardCopyOption.REPLACE_EXISTING)
      copy
    }
  }
  private val tmdb = new clients.HttpTmdbClient(http = tools.RoutingHttpFetch.getOnly(Seq(1483477, 95269).map(id =>
    s"/movie/$id/images?include_image_language=pl,en,null" -> Files.readString(fixtures.resolve(s"images-$id.json"))).toMap),
    apiKey = Some(settings.TmdbApiKey("fake")), language = java.util.Locale.forLanguageTag("pl-PL"), bodies = new _root_.tools.JsonBodies)
  private def hashing(download: PosterDownload = new Recorded()) =
    new PosterHashing(download, new VipsPosterShrinker(binary = None), id => tmdb.posters(id, also = Seq("en")), "pl")

  "a venue's poster" should "match the film it is of, and name it against the namesake the families took" in {
    val h       = hashing()
    val venue   = h.venue(patria).map(_.hash).toSeq
    val broken  = h.film(TmdbId(1483477)).map(_.hash)
    val wajda   = h.film(TmdbId(95269)).map(_.hash)
    (broken.size, wajda.size) shouldBe ((3, PosterEvidence.FilmPosters))
    PosterEvidence.nearest(venue, broken).get should be <= PosterEvidence.VetoMatchBits
    PosterEvidence.nearest(venue, wajda).get should be > PosterEvidence.VetoBits
    PosterEvidence.veto(Some(TmdbId(95269)), Seq(Map(TmdbId(95269) -> PosterEvidence.nearest(venue, wajda), TmdbId(1483477) -> PosterEvidence.nearest(venue, broken))))
      .map(_._1) shouldBe Some(TmdbId(1483477))
  }

  // prod 2026-10-05: TMDB films since deleted answered /images with 404 and their tasks were asked again 11 times
  "a film TMDB no longer has" should "have no posters, not a failure asked again" in {
    val gone = new PosterHashing(new Recorded(), new VipsPosterShrinker(binary = None),
      id => throw new tools.HttpStatusException(404, "GET", s"https://api.themoviedb.org/3/movie/$id/images", None), "pl")
    gone.film(TmdbId(1575247)) shouldBe Nil
    val store = new PosterAnswerStore(new FamilyAnswerStore(new InMemoryTmdbDocuments, clock, feed = new services.tmdb.FiledAnswerFeed), clock)
    asker(store, gone).handle(filmTask(1575247)) shouldBe HandlerOutcome.Done
    store.film(TmdbId(1575247)) shouldBe Answer.Known(Nil)
    val down = new PosterHashing(new Recorded(), new VipsPosterShrinker(binary = None),
      id => throw new tools.HttpStatusException(503, "GET", s"https://api.themoviedb.org/3/movie/$id/images", None), "pl")
    thePoint {
      a[tools.HttpStatusException] should be thrownBy down.film(TmdbId(1))
    }
  }

  // prod 2026-10-05: OCK's "…/event//Vincent. Legenda oceanu PLAKAT_M.jpg" — raw spaces no fetch takes, so "network",
  // asked again 11 times
  "a venue's poster" should "be fetched by its link escaped, as a card serves it" in {
    val asked    = new java.util.concurrent.ConcurrentLinkedQueue[String]
    val download = new PosterDownload {
      def fetch(url: String): Either[String, Path] = { asked.add(url); Left(PosterFailure.Http4xx) }
    }
    new PosterHashing(download, new VipsPosterShrinker(binary = None), _ => Nil, "pl")
      .venue("https://ock.systembiletowy.pl/uploads/event//Vincent. Legenda oceanu PLAKAT_M.jpg") shouldBe None
    asked.toArray.toSeq shouldBe Seq("https://ock.systembiletowy.pl/uploads/event//Vincent.%20Legenda%20oceanu%20PLAKAT_M.jpg")
  }

  "a poster read" should "hash, stay unread when refused, and throw only for a failure that may pass" in {
    PosterHashing.settled("u", Right(PosterHash(7L))) shouldBe Some(PosterHash(7L))
    PosterHashing.settled("u", Left(PosterFailure.DecodeError)) shouldBe None
    PosterHashing.Passing.foreach { reason =>
      the[java.io.IOException] thrownBy PosterHashing.settled("u", Left(reason)) should have message s"poster u: $reason"
    }
  }

  "a film's posters" should "be its country's language first, then English, then none, by votes" in {
    def image(path: String, language: Option[String], votes: Int) = clients.TmdbClient.PosterImage(path, language, 0.667, 0, 0, votes)
    PosterHashing.chosen(Seq(image("/none", None, 9), image("/en", Some("en"), 1), image("/pl-low", Some("pl"), 0), image("/pl", Some("pl"), 3),
      image("/de", Some("de"), 9)), "pl") shouldBe Seq("/pl", "/pl-low", "/en", "/none", "/de")
  }

  "the poster store" should "be a gap until a poster is filed, and hold what was hashed, none for an unreadable one" in {
    val families = new FamilyAnswerStore(new InMemoryTmdbDocuments, clock, feed = new services.tmdb.FiledAnswerFeed)
    val store    = new PosterAnswerStore(families, clock)
    store.venue(patria) shouldBe Answer.Unknown
    store.film(TmdbId(1)) shouldBe Answer.Unknown
    store.file(PosterQuestion.Venue(patria), Seq(HashedPoster(patria, PosterHash(-7L))))
    store.file(PosterQuestion.Film(TmdbId(1)), Seq(HashedPoster("/1.jpg", PosterHash(1L)), HashedPoster("/2.jpg", PosterHash(2L))))
    store.file(PosterQuestion.Venue("https://gone"), Nil)
    store.file(PosterQuestion.Film(TmdbId(2)), Nil)
    thePoint {
      (store.venue(patria), store.film(TmdbId(1)), store.venue("https://gone"), store.film(TmdbId(2))) shouldBe
        ((Answer.Known(Some(PosterHash(-7L))), Answer.Known(Seq(PosterHash(1L), PosterHash(2L))), Answer.Known(None), Answer.Known(Nil)))
      (store.unread(PosterQuestion.Venue("https://gone")), store.unread(PosterQuestion.Film(TmdbId(2)))) shouldBe ((true, false))
      // counted as the families' answers are: one version covers all the agreement reads
      families.version shouldBe 4
      families.changedSince(0).map(_.size) shouldBe Some(4)
    }
  }

  it should "want a poster hashed again only once its hash is a year old" in {
    val store = new PosterAnswerStore(new FamilyAnswerStore(new InMemoryTmdbDocuments, clock, feed = new services.tmdb.FiledAnswerFeed), clock)
    store.wanted(PosterQuestion.Film(TmdbId(1))) shouldBe true
    store.file(PosterQuestion.Film(TmdbId(1)), Seq(HashedPoster("/1.jpg", PosterHash(1L))))
    store.wanted(PosterQuestion.Film(TmdbId(1))) shouldBe false
    clock.advanceSeconds(QuestionPolicies.PosterAge.toSeconds + 1)
    thePoint {
      store.wanted(PosterQuestion.Film(TmdbId(1))) shouldBe true
    }
  }

  // a film asked again (its hashes aged, a young film's week passed) downloads only the posters TMDB added: a TMDB path
  // names one image, so a path filed already is its hash
  "a film's posters hashed again" should "reuse the hashes filed by their path, downloading only the paths not filed" in {
    val paths    = PosterHashing.chosen(tmdb.posters(TmdbId(95269), also = Seq("en")), "pl")
    val filed    = paths.take(3).zipWithIndex.map { case (path, i) => HashedPoster(path, PosterHash(i.toLong)) }
    val download = new Recorded()
    val again    = hashing(download).film(TmdbId(95269), filed)
    download.fetched.get shouldBe paths.size - 3
    again.map(_.path) shouldBe paths
    again.take(3) shouldBe filed
    val families = new FamilyAnswerStore(new InMemoryTmdbDocuments, clock, feed = new services.tmdb.FiledAnswerFeed)
    val store    = new PosterAnswerStore(families, clock)
    store.file(PosterQuestion.Film(TmdbId(95269)), again)
    thePoint {
      store.filed(PosterQuestion.Film(TmdbId(95269))) shouldBe again
      store.filed(PosterQuestion.Venue(patria)) shouldBe Nil
    }
  }

  // the paths are filed as one string, not an array of strings: ~9 bytes of BSON framing a path saved
  it should "file a film's paths compactly, and read back the arrays filed before" in {
    val paths = Seq("/5HArseDNgLicwmq5V2YmnCWE5eo.jpg", "/odd.png", "/x.jpg")
    val doc   = new org.bson.BsonDocument(PosterAnswers.Paths, PosterAnswers.pathsValue(paths))
    doc.getString(PosterAnswers.Paths).getValue shouldBe "5HArseDNgLicwmq5V2YmnCWE5eo /odd.png x"
    PosterAnswers.pathsOf(doc) shouldBe paths
    PosterAnswers.pathsOf(new org.bson.BsonDocument(PosterAnswers.Paths,
      org.mongodb.scala.bson.BsonArray.fromIterable(paths.map(org.bson.BsonString(_))))) shouldBe paths
  }

  // the poster research of 2026-11-11: 3% of right venue-film pairs matched only TMDB's posters of the day, most of
  // them films released within ~60 days -- TMDB gets the local artwork around a release, after the film was filed
  it should "want a film released within the young window hashed again a week on, an older film only a year on" in {
    val premiere = java.time.LocalDate.ofInstant(clock.instant(), java.time.ZoneOffset.UTC).plusDays(30)
    val store    = new PosterAnswerStore(new FamilyAnswerStore(new InMemoryTmdbDocuments, clock, feed = new services.tmdb.FiledAnswerFeed), clock,
      released = Map(TmdbId(1) -> premiere, TmdbId(2) -> premiere.minusYears(3)).get)
    Seq(1, 2, 3).foreach(film => store.file(PosterQuestion.Film(TmdbId(film)), Seq(HashedPoster(s"/$film.jpg", PosterHash(film.toLong)))))
    clock.advanceSeconds(QuestionPolicies.YoungPosterAge.toSeconds - 60)
    Seq(1, 2, 3).map(film => store.wanted(PosterQuestion.Film(TmdbId(film)))) shouldBe Seq(false, false, false)
    clock.advanceSeconds(120)
    Seq(1, 2, 3).map(film => store.wanted(PosterQuestion.Film(TmdbId(film)))) shouldBe Seq(true, false, false)
    // filed again, still within the window: a week on again; once past it, a year
    store.file(PosterQuestion.Film(TmdbId(1)), Seq(HashedPoster("/1.jpg", PosterHash(1L))))
    store.wanted(PosterQuestion.Film(TmdbId(1))) shouldBe false
    clock.advanceSeconds((QuestionPolicies.YoungFilmWindow * 2).toSeconds)   // the premiere 30 days ahead, now 90 days past
    store.wanted(PosterQuestion.Film(TmdbId(1))) shouldBe true
    store.file(PosterQuestion.Film(TmdbId(1)), Seq(HashedPoster("/1.jpg", PosterHash(1L))))
    clock.advanceSeconds(QuestionPolicies.YoungPosterAge.toSeconds * 2)
    thePoint {
      store.wanted(PosterQuestion.Film(TmdbId(1))) shouldBe false
    }
  }

  "a poster to hash" should "go on the queue once, however often the stage meets it" in {
    val queue = new InMemoryTaskQueue
    val posters = Set[PosterQuestion](PosterQuestion.Venue(patria), PosterQuestion.Film(TmdbId(95269)))
    val memory = new QuestionMemory(new InMemoryTmdbDocuments, "pl-PL")
    AgreementQuestions.enqueue(queue, posters.map(Question.Poster(_)), memory, clock.instant())
    AgreementQuestions.enqueue(queue, posters.map(Question.Poster(_)), memory, clock.instant())
    queue.monitor().counts.values.sum shouldBe 2
  }

  it should "be hashed and filed, a projection asked for, and skipped once filed" in {
    val store       = new PosterAnswerStore(new FamilyAnswerStore(new InMemoryTmdbDocuments, clock, feed = new services.tmdb.FiledAnswerFeed), clock)
    val download    = new Recorded()
    val projections = new AtomicInteger
    val handler     = asker(store, hashing(download), () => { projections.incrementAndGet(); () })
    val task        = venueTask()
    handler.handle(task) shouldBe HandlerOutcome.Done
    store.venue(patria).answered.flatten shouldBe defined
    projections.get shouldBe 1
    handler.handle(task) shouldBe HandlerOutcome.Skipped
    download.fetched.get shouldBe 1
    handler.handle(filmTask(1483477)) shouldBe HandlerOutcome.Done
    store.film(TmdbId(1483477)).answered.map(_.size) shouldBe Some(3)
  }

  // the review pages show a candidate's TMDB poster: the paths hashed, filed beside their hashes, in their order — one
  // filing, counted once, as a filing without them was
  it should "file a film's poster paths beside the hashes read from them" in {
    val families = new FamilyAnswerStore(new InMemoryTmdbDocuments, clock, feed = new services.tmdb.FiledAnswerFeed)
    val store    = new PosterAnswerStore(families, clock)
    asker(store, hashing()).handle(filmTask(1483477)) shouldBe HandlerOutcome.Done
    val filed = families.document(PosterAnswers.idOf(PosterQuestion.Film(TmdbId(1483477)))).get
    val paths = PosterHashing.chosen(tmdb.posters(TmdbId(1483477), also = Seq("en")), "pl")
    PosterAnswers.pathsOf(filed) shouldBe paths
    paths should have size 3
    store.film(TmdbId(1483477)).answered.map(_.size) shouldBe Some(3)
    families.version shouldBe 1
    // a venue's poster is filed under its own URL: no path beside it
    store.file(PosterQuestion.Venue(patria), Seq(HashedPoster(patria, PosterHash(-7L))))
    thePoint {
      PosterAnswers.pathsOf(families.document(PosterAnswers.idOf(PosterQuestion.Venue(patria))).get) shouldBe Nil
    }
  }

  // prod PL 2026-10-06: biletyna.pl refused all 226 of its posters (403) and each was filed as "no poster" for a year —
  // a failed read taken for data, the poster evidence for Binti, Fritzi and the rest gone with it
  it should "be filed as unread when the origin refuses it, asked again a week on, and asked again minutes on when the failure may pass" in {
    val store  = new PosterAnswerStore(new FamilyAnswerStore(new InMemoryTmdbDocuments, clock, feed = new services.tmdb.FiledAnswerFeed), clock)
    val memory = new QuestionMemory(new InMemoryTmdbDocuments, "pl-PL")
    val task   = venueTask()
    asker(store, hashing(new Recorded(Some(PosterFailure.Timeout))), memory = memory).handle(task) shouldBe HandlerOutcome.Done
    store.venue(patria) shouldBe Answer.Unknown
    clock.advanceSeconds(QuestionPolicies.FirstFailureWait.toSeconds + 1)
    asker(store, hashing(new Recorded(Some(PosterFailure.Http4xx))), memory = memory).handle(task) shouldBe HandlerOutcome.Done
    (store.venue(patria), store.unread(PosterQuestion.Venue(patria))) shouldBe ((Answer.Known(None), true))
    store.fresh(PosterQuestion.Venue(patria)) shouldBe true
    clock.advanceSeconds(QuestionPolicies.PosterUnreadAge.toSeconds + 1)
    thePoint {
      store.fresh(PosterQuestion.Venue(patria)) shouldBe false
    }
  }

  // the 226 biletyna.pl posters as prod filed them on 2026-10-06: no hash, not marked unread
  it should "want a venue poster filed as none before a failed read was told from data a week on, as an unread one" in {
    val families = new FamilyAnswerStore(new InMemoryTmdbDocuments, clock, feed = new services.tmdb.FiledAnswerFeed)
    val store    = new PosterAnswerStore(families, clock)
    val biletyna = "https://biletyna.pl/file/get/id/394113"
    families.put(PosterAnswers.idOf(PosterQuestion.Venue(biletyna)), new org.bson.BsonDocument("hashes", org.bson.BsonNull.VALUE))
    store.file(PosterQuestion.Film(TmdbId(2)), Nil)
    store.venue(biletyna) shouldBe Answer.Known(None)
    store.fresh(PosterQuestion.Venue(biletyna)) shouldBe true
    clock.advanceSeconds(QuestionPolicies.PosterUnreadAge.toSeconds + 1)
    thePoint {
      (store.wanted(PosterQuestion.Venue(biletyna)), store.fresh(PosterQuestion.Venue(biletyna))) shouldBe ((true, false))
      // a film TMDB keeps no poster of is data, not a failed read: read for a year
      store.wanted(PosterQuestion.Film(TmdbId(2))) shouldBe false
    }
  }

  // prod PL 2026-10-06: Kino Kryterium's poster host times out the worker, so 17 of its posters were asked again 10
  // times and more, and the correction waiting on one never decided
  it should "be given up on once its fetch has failed the policy's attempts in a row, filed as unread and remembered so" in {
    val store    = new PosterAnswerStore(new FamilyAnswerStore(new InMemoryTmdbDocuments, clock, feed = new services.tmdb.FiledAnswerFeed), clock)
    val memory   = new QuestionMemory(new InMemoryTmdbDocuments, "pl-PL")
    val download = new Recorded(Some(PosterFailure.Timeout))
    val timeouts = asker(store, hashing(download), memory = memory)
    // each failure waited out before the next ask: one asked inside its wait is not asked
    def attempt() = { val outcome = timeouts.handle(venueTask()); clock.advanceSeconds(QuestionPolicies.MaxFailureWait.toSeconds + 1); outcome }
    (1 until QuestionPolicies.PosterGiveUpAttempts).foreach(_ => attempt() shouldBe HandlerOutcome.Done)
    store.venue(patria) shouldBe Answer.Unknown
    attempt() shouldBe HandlerOutcome.Done
    (store.venue(patria), store.unread(PosterQuestion.Venue(patria))) shouldBe ((Answer.Known(None), true))
    // hashed again sooner than a read poster: the host may answer again
    store.wanted(PosterQuestion.Venue(patria)) shouldBe false
    memory.due(Set[Question](Question.Poster(PosterQuestion.Venue(patria))), clock.instant()) shouldBe empty
    clock.advanceSeconds(QuestionPolicies.PosterUnreadAge.toSeconds + 1)
    thePoint {
      store.wanted(PosterQuestion.Venue(patria)) shouldBe true
      memory.due(Set[Question](Question.Poster(PosterQuestion.Venue(patria))), clock.instant()) should not be empty
    }
  }
  // A turned-away ask (its host's breaker open, or the fleet's pace refusing it) counted as a failed attempt: a flapping
  // poster host, HostRecovery releasing the wait each time its breaker closed, spent the poster's eight attempts in
  // minutes and it was given up on for a week, its evidence lost. A turn-away is a wait now; but a host blocked for a day
  // still ends the ask (the model's input gate waits on every ask terminating), and the run's start is kept with the
  // question, so a worker killed in between neither restarts the day nor ends it early.
  it should "wait out a host that turns its asks away, however often, yet give up once it has been blocked a day, across a restart" in {
    val docs     = new InMemoryTmdbDocuments   // what Mongo keeps: the answers and the question memory's markers
    val store    = new PosterAnswerStore(new FamilyAnswerStore(docs, clock, feed = new services.tmdb.FiledAnswerFeed), clock)
    val question = Question.Poster(PosterQuestion.Venue(patria))
    val blocked  = new PosterDownload { def fetch(url: String) = throw new tools.CircuitOpenException("kinopatria.com", 60000L) }
    val memory   = new QuestionMemory(docs, "pl-PL")
    val flapping = asker(store, hashing(blocked), memory = memory)
    (1 to 3 * QuestionPolicies.PosterGiveUpAttempts).foreach { _ =>
      flapping.handle(venueTask()) shouldBe HandlerOutcome.Done
      memory.recovered("kinopatria.com", clock.instant())   // its breaker closes: HostRecovery releases the wait at once
      clock.advanceSeconds(60)
    }
    store.venue(patria) shouldBe Answer.Unknown
    memory.givenUp(question) shouldBe false
    // killed (no shutdown hook); a new worker over the same stores, the host still blocked a day after the first turn-away
    clock.advanceSeconds(QuestionPolicies.TurnAwayGiveUp.toSeconds - 24 * 60)
    val restarted = new QuestionMemory(docs, "pl-PL")
    thePoint {
      asker(store, hashing(blocked), memory = restarted).handle(venueTask()) shouldBe HandlerOutcome.Done
      (store.venue(patria), store.unread(PosterQuestion.Venue(patria))) shouldBe ((Answer.Known(None), true))
      restarted.givenUp(question) shouldBe true
    }
  }
}

package services.identity
package adapters

import models.{ImdbId, TmdbId}
import services.agreementasks.{AgreementCatalogueQuestions, AgreementQuestions, CatalogueAnswerStore, CatalogueLinkReader, WikidataCatalogueMapping}
import services.tmdb.{FamilyAnswerStore, InMemoryTmdbDocuments, QuestionMemory, QuestionPolicies}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.common.FlicksFilmPages
import services.cinemas.pl.KinotekaClient
import services.enrichment.{LetterboxdClient, WikidataClient}
import services.tasks.{HandlerOutcome, InMemoryTaskQueue}
import tools.{MutableClock, RoutingHttpFetch}

import java.nio.file.{Files, Path}
import java.time.Instant
import java.util.concurrent.atomic.AtomicInteger
import services.identity.vocabulary.{Answer, CatalogueHit, CatalogueId, CatalogueLinks, CatalogueQuestion, Question}
import ratchets.testsupport.ThePoint.thePoint

/** The catalogue take's answers: the links a venue's film page states (recorded Flicks and Kinoteka pages), the ids
 *  Wikidata's SPARQL endpoint maps (recorded answers for DE Webedia ids and Letterboxd slugs), filed among the families'
 *  answers and read back, and asked for on the queue. */
class AgreementCatalogueStoreSpec extends AnyFlatSpec with Matchers {
  private val clock    = new MutableClock(Instant.parse("2026-10-05T00:00:00Z"))
  private val fixtures = Path.of("test", "resources", "fixtures")
  private def recorded(path: String) = Files.readString(fixtures.resolve(path))

  private val empire   = "https://www.flicks.co.uk/movie/empire-of-the-sun/"
  private val goldenBoy = "https://www.flicks.co.uk/movie/nt-live-golden-boy/"
  private val wongKarWai = "https://kinoteka.pl/film/2046/"
  private val pages = Seq(FlicksFilmPages.CatalogueLinkPages, KinotekaClient.CatalogueLinkPages)

  private def venues = new RoutingHttpFetch(Seq(
    "/movie/empire-of-the-sun/" -> recorded("flicks/www.flicks.co.uk/movie/empire-of-the-sun.html"),
    "/movie/nt-live-golden-boy/" -> recorded("flicks/www.flicks.co.uk/movie/nt-live-golden-boy.html"),
    "/film/2046/"                -> recorded("kinoteka/kinoteka.pl/film/2046")), unroutedIsNotFound = true)
  private def reader(fetch: RoutingHttpFetch = venues) = new CatalogueLinkReader(pages.map(_ -> fetch))
  private def mapping(letterboxdPages: Seq[(String, String)] = Nil) = new WikidataCatalogueMapping(
    new WikidataClient(new clients.tools.UrlFragmentHttpFetch(Seq(
      "P1265" -> recorded("wikidata/sparql_webedia_items.json"), "P6127" -> recorded("wikidata/sparql_letterboxd_items.json")))),
    new LetterboxdClient(new RoutingHttpFetch(letterboxdPages, unroutedIsNotFound = true)))
  private def store() = new CatalogueAnswerStore(new FamilyAnswerStore(new InMemoryTmdbDocuments, clock, feed = new services.tmdb.FiledAnswerFeed), clock, pages)

  "a venue's film page" should "link the one film it names in each catalogue its client declares, none it links two of" in {
    reader().links(empire) shouldBe Seq(CatalogueId("letterboxd", "empire-of-the-sun"), CatalogueId("rt", "empire_of_the_sun"))
    reader().links(goldenBoy) shouldBe Nil
    reader().links(wongKarWai) shouldBe Seq(CatalogueId("imdb", "tt0212712"))
    CatalogueLinks.of("""<a href="https://www.imdb.com/title/tt1/">a</a> <a href="https://www.imdb.com/title/tt2/">b</a>""", Set("imdb")) shouldBe Nil
  }

  it should "read a Flicks page from the store as evidence, and answer one not stored with no links and no request" in {
    val network = new RoutingHttpFetch(Nil)
    def flicksOver(stored: tools.HttpFetch) = new CatalogueLinkReader(Seq(FlicksFilmPages.CatalogueLinkPages -> stored, KinotekaClient.CatalogueLinkPages -> network))
    flicksOver(venues).links(empire) shouldBe Seq(CatalogueId("letterboxd", "empire-of-the-sun"), CatalogueId("rt", "empire_of_the_sun"))
    flicksOver(tools.StoredOnlyFetch).links(empire) shouldBe Nil
    network.calls shouldBe Nil
    val s = store()
    s.filePage(empire, flicksOver(tools.StoredOnlyFetch).links(empire))
    thePoint {
      s.linked(empire) shouldBe Answer.Known(Nil)
    }
  }

  it should "still fetch a page of a host that is not a stored-only one" in {
    val network = new RoutingHttpFetch(Seq("/film/2046/" -> recorded("kinoteka/kinoteka.pl/film/2046")))
    new CatalogueLinkReader(Seq(FlicksFilmPages.CatalogueLinkPages -> tools.StoredOnlyFetch, KinotekaClient.CatalogueLinkPages -> network))
      .links(wongKarWai) shouldBe Seq(CatalogueId("imdb", "tt0212712"))
    network.calls shouldBe Seq("GET" -> wongKarWai)
  }

  it should "link none when gone for good, and be no question at all on a host no client declares" in {
    reader().links("https://www.flicks.us/movie/gone/") shouldBe Nil
    val s = store()
    thePoint {
      s.linked("https://www.kinoprogramm.com/film/x") shouldBe Answer.Known(Nil)
      s.linked(empire) shouldBe Answer.Unknown
    }
  }

  "a catalogue id" should "map to the item Wikidata states it on, by which property, a Letterboxd slug on none by its own page" in {
    mapping().map(Seq(CatalogueId("webedia", "325279"), CatalogueId("webedia", "1000032825"), CatalogueId("webedia", "144766"))) shouldBe Map(
      CatalogueId("webedia", "325279")     -> Seq(CatalogueHit(Some("Q135441923"), Some(TmdbId(1318829)), Some(ImdbId("tt36112899")), "Wikidata P1265")),
      CatalogueId("webedia", "1000032825") -> Seq(CatalogueHit(Some("Q138644118"), None, None, "Wikidata P8531")))
    val lb = mapping(Seq("/film/kinowo-no-such-slug/" -> recorded("letterboxd/film_inception.html")))
      .map(Seq(CatalogueId("letterboxd", "empire-of-the-sun"), CatalogueId("letterboxd", "kinowo-no-such-slug")))
    thePoint {
      lb(CatalogueId("letterboxd", "empire-of-the-sun")).map(_.via) shouldBe Seq("Wikidata P6127")
      lb(CatalogueId("letterboxd", "kinowo-no-such-slug")) shouldBe Seq(CatalogueHit(None, Some(TmdbId(27205)), Some(ImdbId("tt1375666")), "Letterboxd"))
    }
  }

  "the catalogue store" should "be a gap until filed, hold what was filed, and count among the families' answers" in {
    val families = new FamilyAnswerStore(new InMemoryTmdbDocuments, clock, feed = new services.tmdb.FiledAnswerFeed)
    val s        = new CatalogueAnswerStore(families, clock, pages)
    val fantasy  = CatalogueId("webedia", "325279")
    s.mapped(fantasy) shouldBe Answer.Unknown
    s.fileMapped(fantasy, Seq(CatalogueHit(Some("Q135441923"), Some(TmdbId(1318829)), Some(ImdbId("tt36112899")), "Wikidata P1265")))
    s.filePage(empire, Seq(CatalogueId("letterboxd", "empire-of-the-sun")))
    thePoint {
      s.mapped(fantasy) shouldBe Answer.Known(Seq(CatalogueHit(Some("Q135441923"), Some(TmdbId(1318829)), Some(ImdbId("tt36112899")), "Wikidata P1265")))
      s.linked(empire) shouldBe Answer.Known(Seq(CatalogueId("letterboxd", "empire-of-the-sun")))
      families.version shouldBe 2
    }
  }

  it should "ask an id no item states again after a month, a mapped one after a year" in {
    val s = store()
    val (mapped, unmapped) = (CatalogueId("webedia", "1"), CatalogueId("webedia", "2"))
    s.fileMapped(mapped, Seq(CatalogueHit(Some("Q1"), Some(TmdbId(1)), None, "Wikidata P1265")))
    s.fileMapped(unmapped, Nil)
    Seq(mapped, unmapped).map(id => s.wanted(CatalogueQuestion.Id(id))) shouldBe Seq(false, false)
    clock.advanceSeconds(QuestionPolicies.CatalogueUnmappedAge.toSeconds + 1)
    thePoint {
      Seq(mapped, unmapped).map(id => s.wanted(CatalogueQuestion.Id(id))) shouldBe Seq(false, true)
    }
  }

  "catalogue questions" should "go on the queue a batch of ids per source and a page each, once however often met" in {
    val queue = new InMemoryTaskQueue
    val questions = (1 to AgreementCatalogueQuestions.Batch + 1).map(i => CatalogueQuestion.Id(CatalogueId("webedia", i.toString))).toSet[CatalogueQuestion] +
      CatalogueQuestion.Id(CatalogueId("letterboxd", "x")) + CatalogueQuestion.Page(empire)
    val memory = new QuestionMemory(new InMemoryTmdbDocuments, "pl-PL")
    AgreementQuestions.enqueue(queue, questions.map(Question.Catalogue(_)), memory, clock.instant())
    AgreementQuestions.enqueue(queue, questions.map(Question.Catalogue(_)), memory, clock.instant())
    queue.monitor().counts.values.sum shouldBe 4
  }

  it should "be mapped and read and filed, a projection asked for, and skipped once filed" in {
    val s           = store()
    val projections = new AtomicInteger
    val fetch       = venues
    val handler     = AgreementAskers.over(new FamilyAnswerStore(new InMemoryTmdbDocuments, clock, feed = new services.tmdb.FiledAnswerFeed), clock)(catalogue = s, mapping = mapping(),
      pages = reader(fetch), filed = () => { projections.incrementAndGet(); () })
    val ids         = AgreementAskers.task(Seq("325279", "144766").map(id => Question.Catalogue(CatalogueQuestion.Id(CatalogueId("webedia", id))))*)()
    handler.handle(ids) shouldBe HandlerOutcome.Done
    (s.mapped(CatalogueId("webedia", "325279")).answered.map(_.flatMap(_.tmdb)), s.mapped(CatalogueId("webedia", "144766"))) shouldBe
      ((Some(Seq(TmdbId(1318829))), Answer.Known(Nil)))
    val page = AgreementAskers.task(Question.Catalogue(CatalogueQuestion.Page(empire)))()
    thePoint {
      handler.handle(page) shouldBe HandlerOutcome.Done
      s.linked(empire).answered.map(_.size) shouldBe Some(2)
      handler.handle(page) shouldBe HandlerOutcome.Skipped
      fetch.calls.size shouldBe 1
      projections.get shouldBe 2
    }
  }

  "the hits of a mapped id" should "come from the items Wikidata states, else a Letterboxd page that carries an id" in {
    WikidataCatalogueMapping.statedHits(Nil) shouldBe None
    WikidataCatalogueMapping.statedHits(Seq(WikidataClient.StatingItem("Q1", "P6127", Some(TmdbId(42)), None))) shouldBe
      Some(Seq(CatalogueHit(Some("Q1"), Some(TmdbId(42)), None, "Wikidata P6127")))
    WikidataCatalogueMapping.letterboxdHits(LetterboxdClient.FilmIds(None, None)) shouldBe None
    WikidataCatalogueMapping.letterboxdHits(LetterboxdClient.FilmIds(None, Some(ImdbId("tt1")))) shouldBe
      Some(Seq(CatalogueHit(None, None, Some(ImdbId("tt1")), "Letterboxd")))
  }
}

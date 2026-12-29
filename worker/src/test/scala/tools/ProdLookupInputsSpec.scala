package tools

import models.{ArchivedScrape, CinemaMovie, Country, Movie, Showtime, SuccessfulScrape, TmdbId}
import org.bson.{BsonArray, BsonDateTime, BsonDocument, BsonInt32, BsonString}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.*
import services.tmdb.{InMemoryTmdbDocuments, QuestionMemory, TmdbKind, TmdbStore}

import java.time.{Clock, Instant, LocalDateTime, ZoneOffset}
import scala.jdk.CollectionConverters.*
import services.identity.vocabulary.{Answer, CandidateQuery, Hit, Question}
import ratchets.testsupport.ThePoint.thePoint

/** The live drift check's whole resolve answers its questions as the worker answers its model — prod's TMDB store, venue
 *  pages and question memory first, the recording only where the worker would ask live — over what a recording captured
 *  of them, and resolves the listings prod's model read: the accepted ones. */
class ProdLookupInputsSpec extends AnyFlatSpec with Matchers with ScratchDirectories {
  private val clock    = Clock.fixed(Instant.parse("2026-10-25T00:30:00Z"), ZoneOffset.UTC)
  private val poland   = Country.Poland
  private val language = poland.language.toLanguageTag

  private def query(ids: Int*)  = new BsonDocument("ids", new BsonArray(ids.map(new BsonInt32(_)).asJava))
  private def hitDoc(hit: Hit)   = new BsonDocument("hit", TmdbStore.hitDoc(hit))
  private val prinz2026 = Hit(TmdbId(1001), "Der kleine Prinz", None, Some(2026), 6.0)
  private val prinz2015 = Hit(TmdbId(37627), "Der kleine Prinz", None, Some(2015), 3.5)
  private val prinzSearch = TmdbStore.titleSearchId(language, "Der kleine Prinz")
  private val prod = ProdLookupInputs.Captured(
    answers = Map(TmdbKind.Query -> Map(prinzSearch -> query(1001)), TmdbKind.Film -> Map("1001" -> hitDoc(prinz2026))), whole = Map.empty, pages = Nil)

  private def lookupsOver(docs: ProdLookupInputs.Held, live: IdentityLookups) = ProdLookupInputs.lookups(docs, Nil, Nil, live, poland, clock)

  "the worker's lookups over a capture" should "answer from prod's store ahead of the recording's live answer, and the recording's on a gap" in {
    val live    = new KnownSearchesLookups(Map(CandidateQuery.Title("Der kleine Prinz") -> Seq(prinz2015), CandidateQuery.Title("Neu") -> Seq(Hit(TmdbId(5), "Neu", None, None, 1.0))))
    val lookups = lookupsOver(new ProdLookupInputs.Held(prod), live)
    lookups.candidates(CandidateQuery.Title("Der kleine Prinz")).answered.map(_.map(_.tmdbId)) shouldBe Some(Seq(TmdbId(1001)))
    live.asked.get shouldBe 0
    lookups.candidates(CandidateQuery.Title("Neu")).answered.map(_.map(_.tmdbId)) shouldBe Some(Seq(TmdbId(5)))
  }

  it should "leave a gap prod's question memory holds back a gap, never asking the recording" in {
    val held = new ProdLookupInputs.Held(prod)
    new QuestionMemory(held, language).unanswered(Seq(Question.Candidate(CandidateQuery.Title("Neu"))), clock.instant())
    val live = new KnownSearchesLookups(Map(CandidateQuery.Title("Neu") -> Seq(Hit(TmdbId(5), "Neu", None, None, 1.0))))
    lookupsOver(held, live).candidates(CandidateQuery.Title("Neu")) shouldBe Answer.Unknown
    live.asked.get shouldBe 0
  }

  // 2026-12-15..29, UK Storyhouse Chester's "Jekyll & Hyde + Live Score": prod refuses the 1990 film its families agree on,
  // the venue's synopsis naming words of the 2016 film's overview. The live drift check read no overview at all -- the
  // capture holds a film's answer, never its whole document -- took the film, and IdentityIncrementalDrift called it drift.
  it should "read a captured film's cast and overview from the recording, and those of a film prod does not hold as the gap it is" in {
    val billed    = Seq("Riley Osborne")
    val described = services.identity.vocabulary.ProseWords.ofDescription(Seq("A Budapest boy meets Eliasz."))
    val recorded = new ForwardingIdentityLookups(new KnownSearchesLookups(Map.empty)) {
      override def cast(tmdbId: TmdbId)     = Answer.Known(Some(billed))
      override def overview(tmdbId: TmdbId) = Answer.Known(Some(described))
    }
    val record  = hitDoc(prinz2026).append("record", IdentityAnswerBson.film(Some(measures.Film("Der kleine Prinz", year = Some(2026)))))
    val capture = prod.copy(answers = prod.answers.updated(TmdbKind.Film, Map("1001" -> record)))
    val lookups = ProdLookupInputs.wholeRecordsFrom(lookupsOver(new ProdLookupInputs.Held(capture), recorded), recorded)
    thePoint {
      (lookups.cast(TmdbId(1001)).answered.flatten, lookups.overview(TmdbId(1001)).answered.flatten) shouldBe (Some(billed), Some(described))
      (lookups.cast(TmdbId(5)), lookups.overview(TmdbId(5))) shouldBe (Answer.Unknown, Answer.Unknown)
    }
  }

  it should "read a listing's venue detail from prod's venue pages, as the model does" in {
    val page    = "http://kinopalacowe.pl/filmy/15308-festiwal-piec-smakow-morze-zote/"
    val listing = ModelRead.corpus(Seq(models.KinoPalacowe -> Seq(film(models.KinoPalacowe, "Festiwal Pięć Smaków: Morze żółte", Some(page)))),
      services.titles.TitleNormalizer.forCountry(poland)).head
    val enrichers = ProdLookupInputs.enrichersOf(poland, clock)
    val group     = enrichers.find(_.cinema == models.KinoPalacowe).map(_.detailGroup).getOrElse(fail("no Kino Pałacowe detail enricher"))
    val read      = new BsonDocument("_id", new BsonString(s"$group|$page")).append("group", new BsonString(group)).append("page", new BsonString(page))
      .append("readAt", new BsonDateTime(clock.millis())).append("director", new BsonArray(Seq(new BsonString("Na Hong-jin")).asJava))
      .append("releaseYear", new BsonInt32(2026))
    val lookups = ProdLookupInputs.lookups(new ProdLookupInputs.Held(prod.copy(pages = Seq(read))), Seq(read), enrichers, new KnownSearchesLookups(Map.empty), poland, clock)
    val facts   = lookups.detail(listing).answered.flatten.getOrElse(fail(s"no detail for $listing"))
    thePoint {
      (facts.directors, facts.year) shouldBe (Seq("Na Hong-jin"), Some(2026))
    }
  }

  "a capture" should "keep what a resolve read of prod's store, answers apart from whole documents, and write nothing to prod" in {
    val store = new InMemoryTmdbDocuments
    store.put(TmdbKind.Query, Seq(prinzSearch -> query(1001), TmdbStore.titleSearchId(language, "Unasked") -> query(9)))
    store.put(TmdbKind.Film, Seq("1001" -> hitDoc(prinz2026), "9" -> hitDoc(Hit(TmdbId(9), "Unasked", None, None, 1.0))))
    val listings = ModelRead.corpus(Seq(models.Helios -> Seq(film(models.Helios, "Der kleine Prinz", None))),
      services.titles.TitleNormalizer.forCountry(poland))
    val captured = ProdLookupInputs.capture(store, Nil, listings, Nil, poland, clock)
    captured.answers(TmdbKind.Query).keySet should contain(prinzSearch)
    captured.answers(TmdbKind.Film).keySet shouldBe Set("1001")
    captured.answers.values.flatMap(_.keys) should not contain TmdbStore.titleSearchId(language, "Unasked")
    store.size(TmdbKind.Marker) shouldBe 0
  }

  it should "read back as written, and be none for a recording made before it" in {
    val root = tempDirectory("recording")
    ProdLookupInputs.readFrom(root, "de") shouldBe None
    val whole = ProdLookupInputs.Captured(prod.answers, Map(TmdbKind.Marker -> Map("unanswered|x" -> new BsonDocument("fetchedAt", new org.bson.BsonInt64(5L)))),
      Seq(new BsonDocument("_id", new BsonString("g|p"))))
    thePoint {
      ProdLookupInputs.write(root, "de", whole) shouldBe ProdLookupInputs.path(root, "de")
      ProdLookupInputs.readFrom(root, "de") shouldBe Some(whole)
    }
  }

  "the listings prod's model read" should "be each venue's accepted listing, the recording's scrape only where it accepted none" in {
    val scraped  = Seq(venue(models.Helios, "Nowy, wstrzymany"), venue(models.Multikino, "Film Multikina"))
    val accepted = Seq(venue(models.Helios, "Stary, przyjęty"), venue(models.KinoMuza, "Film Muzy"), venue(models.Rialto))
    ProdListings.merged(scraped, accepted).map(row => row.cinema -> row.films.map(_.movie.title)) shouldBe
      Seq(models.Helios -> Seq("Stary, przyjęty"), models.Multikino -> Seq("Film Multikina"), models.KinoMuza -> Seq("Film Muzy"))
  }

  // 2026-11-15, PL "NT Live: Mizantrop": prod took its film at sixteen venues through two departed listings it kept
  // (Kino Nowe Horyzonty's, Kinoteka's), whose venue pages carried the year and director. The recorder captured pages
  // for the billed listings alone, so the live drift check's whole resolve read the kept two as bare titles, took no
  // film, and IdentityIncrementalDrift called prod's right take drift for every venue.
  "the listings a capture reads" should "be the billed and the kept a billed listing still bills the title of, their pages with them" in {
    val normalizer = services.titles.TitleNormalizer.forCountry(poland)
    val nh   = "https://www.kinonh.pl/artykul.s?id=23063"
    val kept = ModelRead.corpus(Seq(models.KinoMuza -> Seq(film(models.KinoMuza, "Mizantrop", Some(nh))),
      models.Multikino -> Seq(film(models.Multikino, "Matilda", Some("https://example.org/matilda")))), normalizer)
    val read = ProdLookupInputs.modelInput(Seq(models.Helios -> Seq(film(models.Helios, "NT Live: Mizantrop", None))), kept, poland)
    read.flatMap(_.page) shouldBe Seq(nh)
    read.map(_.key) should contain(kept.head.key)
  }

  private def film(cinema: models.Cinema, title: String, page: Option[String]) =
    CinemaMovie(Movie(title), cinema, None, page, None, Nil, Nil, Seq(Showtime(LocalDateTime.of(2026, 10, 26, 18, 0), None, None, Nil)))
  private def venue(cinema: models.Cinema, titles: String*) = ArchivedScrape(cinema, None,
    Some(SuccessfulScrape(Instant.parse("2026-10-24T06:00:00Z"), listingComplete = true, films = titles.map(film(cinema, _, None)))), None)
}

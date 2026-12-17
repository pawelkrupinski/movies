package services.lookupfill

import models.{TmdbId, TmdbPersonId}
import scala.concurrent.duration.*
import scala.util.{Failure, Success}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import services.enrichment.{ImdbClient, ImdbWire}
import services.enrichment.ImdbWire.given
import services.lookupfill.TmdbMinimalWire.given
import services.identity.vocabulary.{Answer, CandidateQuery}
import services.tmdb.TmdbStore
import settings.IdentityLookupFillRate
import tools.HttpStatusException
import tools.ThePoint.thePoint

/** The pure decisions the lookup fill's classes dispatch: what a response files, what a refresh reaches, a round's pace. */
class TmdbFilingsSpec extends AnyFlatSpec with Matchers {
  private val minimalOf: String => TmdbMinimalWire.Body = Json.parse(_).as[TmdbMinimalWire.Body]
  private val reply: String => ImdbWire.Reply          = Json.parse(_).as[ImdbWire.Reply]

  "a TMDB title search" should "file its ranked results by language and query, none when narrowed by a year" in {
    val url = "https://api.themoviedb.org/3/search/movie?api_key=k&language=pl-PL&query=lalka"
    thePoint {
      TmdbFilings.ofGet("GET", url, Success("""{"results":[]}"""), minimalOf) shouldBe
        Seq(TmdbFiling.Question(TmdbStore.titleSearchId("pl-PL", "lalka"), Nil))
      TmdbFilings.ofGet("GET", url + "&year=1968", Success("""{"results":[]}"""), minimalOf) shouldBe Nil
    }
  }

  "a response that answers no identity question" should "file nothing, whatever the method or failure" in {
    val url = "https://api.themoviedb.org/3/search/movie?language=pl-PL&query=lalka"
    thePoint {
      TmdbFilings.ofGet("POST", url, Success("{}"), minimalOf) shouldBe Nil
      TmdbFilings.ofGet("GET", url, Failure(new HttpStatusException(404, "GET", "https://x", None)), minimalOf) shouldBe Nil
      TmdbFilings.ofGet("GET", "https://example.org/x", Success("{}"), minimalOf) shouldBe Nil
    }
  }

  "a 404 on a person's credits" should "be filed as no credits" in {
    thePoint {
      TmdbFilings.ofGet("GET", "https://api.themoviedb.org/3/person/7/movie_credits", Failure(new HttpStatusException(404, "GET", "https://x", None)), minimalOf) shouldBe
        Seq(TmdbFiling.Person(TmdbPersonId(7), Nil, Nil))
    }
  }

  "a film's record" should "be filed as the partial its append_to_response names, none else" in {
    val base = "https://api.themoviedb.org/3/movie/5?language="
    thePoint {
      TmdbFilings.ofGet("GET", base + "en-US&append_to_response=alternative_titles", Success("""{"id":5}"""), minimalOf)
        .collect { case f: TmdbFiling.FilmPartial => f.partial } shouldBe Seq(TmdbStore.Partial.English)
      TmdbFilings.ofGet("GET", base + "pl-PL&append_to_response=credits", Success("""{"id":5}"""), minimalOf)
        .collect { case f: TmdbFiling.FilmPartial => f.partial } shouldBe Seq(TmdbStore.Partial.Local)
      TmdbFilings.ofGet("GET", base + "pl-PL", Success("""{"id":5}"""), minimalOf) shouldBe Nil
    }
  }

  "a POST to anywhere but IMDb's endpoint" should "have no failure key and file nothing" in {
    thePoint {
      TmdbFilings.postFailureKey("https://example.org/graphql", "{}") shouldBe None
      TmdbFilings.ofPost("https://example.org/graphql", "{}", Success("{}"), reply) shouldBe Nil
    }
  }

  "a failed POST to IMDb's endpoint" should "file nothing when its body names neither a titles query nor a record" in {
    thePoint {
      TmdbFilings.ofPost(ImdbClient.Endpoint, "{}", Failure(new RuntimeException("down")), reply) shouldBe Nil
      TmdbFilings.ofPost(ImdbClient.Endpoint, "{}", Failure(new HttpStatusException(404, "GET", "https://x", None)), reply) shouldBe Nil
    }
  }

  "a refresh's reach" should "be none while the model is not up, and the families' questions once each when it is" in {
    val fold = (s: String) => s.toLowerCase(java.util.Locale.ROOT)
    val a = TmdbFilmRefresh.Family(Set(CandidateQuery.Title("Zar")), Set(TmdbId(7)), Set("Zar"))
    val b = TmdbFilmRefresh.Family(Set(CandidateQuery.Title("Lalka"), CandidateQuery.Title("Zar")), Set(TmdbId(8)), Set("Lalka"))
    val c = TmdbFilmRefresh.Family(Set(CandidateQuery.Title("Other")), Set(TmdbId(9)), Set("Other"))
    TmdbFilmRefresh.Reach.decide(Seq(TmdbId(7)), Seq(Answer.Unknown), None, fold) shouldBe TmdbFilmRefresh.Reach(0, Nil)
    val reach = TmdbFilmRefresh.Reach.decide(Seq(TmdbId(7), TmdbId(8)), Seq(Answer.Unknown, Answer.Unknown), Some(Seq(a, b, c)), fold)
    thePoint {
      reach.families shouldBe 2
      reach.queries.toSet shouldBe Set(CandidateQuery.Title("Zar"), CandidateQuery.Title("Lalka"))
      reach.queries should have size 2
    }
  }

  "a round's rate" should "halve after an overload of the paced host, and double back up to the configured one" in {
    val configured = IdentityLookupFillRate(60)
    thePoint {
      LookupFill.next(IdentityLookupFillRate(40), configured, paceOverloaded = true) shouldBe IdentityLookupFillRate(20)
      LookupFill.next(IdentityLookupFillRate(20), configured, paceOverloaded = false) shouldBe IdentityLookupFillRate(40)
      LookupFill.next(IdentityLookupFillRate(40), configured, paceOverloaded = false) shouldBe configured
      LookupFill.effective(Some(IdentityLookupFillRate(10)), configured) shouldBe IdentityLookupFillRate(10)
      LookupFill.effective(Some(IdentityLookupFillRate(90)), configured) shouldBe configured
      LookupFill.effective(None, configured) shouldBe configured
    }
  }

  "a round's span" should "be the window at first, then the time since the last round, never more than the window or below zero" in {
    val now = java.time.Instant.parse("2026-12-03T10:00:00Z")
    thePoint {
      LookupFill.span(None, now, 10.minutes) shouldBe 10.minutes
      LookupFill.span(Some(now.minusSeconds(120)), now, 10.minutes) shouldBe 120.seconds
      LookupFill.span(Some(now.minusSeconds(3600)), now, 10.minutes) shouldBe 10.minutes
      LookupFill.span(Some(now.plusSeconds(60)), now, 10.minutes) shouldBe 0.seconds
    }
  }
}

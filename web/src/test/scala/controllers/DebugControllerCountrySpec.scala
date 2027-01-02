package controllers

import tools.SpecClock.given

import models.{CinemaCityWroclavia, Country, MovieRecord, SourceData}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.Mode
import play.api.test.FakeRequest
import play.api.test.Helpers.*


/**
 * The Dev-only `/debug` country switch: with per-country debug stacks wired, a
 * `?country=xx` param (sticky via cookie) makes the corpus table read THAT
 * country's Mongo db SAME-ORIGIN, and the navbar switcher emits `?country=`
 * links instead of navigating to the other country's production host (which
 * 404s /debug). In the single-country holder prod + other specs use, the param
 * is ignored.
 */
class DebugControllerCountrySpec extends AnyFlatSpec with Matchers {

  private def corpusStack(country: Country, title: String) = new DebugStack(
    country,
    new services.movies.InMemoryMovieRepository(Seq(
      (title, Some(2021), MovieRecord(data = Map(CinemaCityWroclavia -> SourceData(title = Some(title)))))), normalizer = services.titles.TitleNormalizer.forCountry(country)),
    services.cadence.RatingCadenceReader.empty,
    services.attempts.EnrichmentAttemptReader.empty, clock = tools.SpecClock.Pinned, urls = testsupport.RootUrls.siteUrls)

  private val plStack = corpusStack(Country.Poland, "Pl Only Film")
  private val ukStack = corpusStack(Country.UnitedKingdom, "Uk Only Film")

  private def switchingController =
    TestDebugController.build(Seq.empty, Mode.Dev, debugCountries = Some(
      DebugCountries.of(plStack, Map(Country.UnitedKingdom -> ukStack), play.api.Mode.Dev)))._1

  "GET /debug?country=uk" should "read the UK corpus and stamp the sticky cookie" in {
    val result = switchingController.corpusPage().apply(FakeRequest(GET, "/debug?country=uk"))

    status(result) shouldBe OK
    val html = contentAsString(result)
    html should include("Uk Only Film")
    html should not include ("Pl Only Film")
    cookies(result).get(DebugCountries.CookieName).map(_.value) shouldBe Some("uk")
  }

  it should "render a SAME-ORIGIN ?country= switcher, not a link to the UK production host" in {
    val html = contentAsString(switchingController.corpusPage().apply(FakeRequest(GET, "/debug?country=uk")))
    // The switcher stays on this origin…
    html should include("?country=uk")
    html should include("?country=pl")
    // …and never sends you to the UK prod deployment (which 404s /debug).
    html should not include ("showtimes.cc")
    // The switched-to country is the selected option.
    html should include("""value="/debug?country=uk" selected""")
  }

  "GET /debug (cookie only)" should "keep the UK selection across the plain tab links" in {
    val html = contentAsString(switchingController.corpusPage().apply(
      FakeRequest(GET, "/debug").withCookies(play.api.mvc.Cookie(DebugCountries.CookieName, "uk"))))
    html should include("Uk Only Film")
    html should not include ("Pl Only Film")
  }

  "GET /debug (no selection)" should "read the boot country's corpus" in {
    val html = contentAsString(switchingController.corpusPage().apply(FakeRequest(GET, "/debug")))
    html should include("Pl Only Film")
    html should not include ("Uk Only Film")
  }

  "GET /debug?country=uk with the switch off (single country)" should "ignore the param and read the boot corpus" in {
    val ctrl = TestDebugController.build(Seq.empty, Mode.Dev,
      debugCountries = Some(DebugCountries.single(plStack)))._1
    val result = ctrl.corpusPage().apply(FakeRequest(GET, "/debug?country=uk"))
    val html   = contentAsString(result)
    html should include("Pl Only Film")
    html should not include ("Uk Only Film")
    cookies(result).get(DebugCountries.CookieName) shouldBe None
  }

  // The navbar badge takes the mirror's lag as of the READ, and a restored snapshot's
  // own age separately: an hour-old snapshot of a healthy mirror is not a broken sync.
  "GET /debug from a snapshot read an hour ago" should "show the mirror's lag at the read and the snapshot's age" in {
    val now     = java.time.Instant.parse("2026-10-03T12:00:00Z")
    val readAt  = now.minusSeconds(3600)
    val listing = CorpusListing.read(plStack.movieRepository, testsupport.RootUrls.siteUrls)
    val stack   = new DebugStack(Country.Poland, plStack.movieRepository,
      plStack.ratingCadenceReader, plStack.attemptReader,
      snapshots = DebugStack.Snapshots(corpusListing = Some(() => DebugSnapshot(listing, Some(readAt.minusSeconds(10)), Some(readAt)))),
      clock = tools.SpecClock.Pinned, urls = testsupport.RootUrls.siteUrls)
    val html = contentAsString(TestDebugController.build(Seq.empty, Mode.Dev,
      debugCountries = Some(DebugCountries.single(stack)),
      clock = java.time.Clock.fixed(now, java.time.ZoneOffset.UTC))._1.corpusPage().apply(FakeRequest(GET, "/debug")))

    html should include ("Pl Only Film")
    html should include ("mirror 10s behind")
    html should include ("snapshot 1h old · refreshing")
  }
}

package controllers

import models.{CardId, TmdbId}

import scala.concurrent.Future
import scala.util.{Failure, Success}

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.mvc.Results

/** The pure halves of web controllers that read first and answer after: values in, a reply out, no request, store or logger. */
class WebDecisionsSpec extends AnyFlatSpec with Matchers {

  "an admin admission" should "run the block only when admitted" in {
    var ran = 0
    AdminGate.answer(AdminGate.Admission.Admitted) { ran += 1; Future.successful(Results.Ok) }
    ran shouldBe 1
    val denial = AdminGate.answer(AdminGate.Admission.Denied(Results.Forbidden)) { ran += 1; Future.successful(Results.Ok) }
    ran shouldBe 1
    denial.value.get.get.header.status shouldBe 403
  }

  "a logout's revocation" should "owe a warning for a failed revoke or an unreadable user, and rethrow anything else" in {
    SessionController.revocationNote(Success(None)) shouldBe None
    SessionController.revocationNote(Success(Some(models.UserId("u") -> true))) shouldBe None
    SessionController.revocationNote(Success(Some(models.UserId("u") -> false))).get should include("sessions of u could not be revoked")
    SessionController.revocationNote(Failure(SignedInUser.LookupFailed(new RuntimeException("db")))).get should include("user unreadable")
    val boom = new IllegalStateException("x")
    the[IllegalStateException] thrownBy SessionController.revocationNote(Failure(boom)) shouldBe boom
  }

  "the browse facet" should "be the first given: country, director, cast, genre" in {
    BrowsePage.facet(Some("c"), Some("d"), None, None).map(_._1) shouldBe Some("c")
    BrowsePage.facet(None, Some("d"), Some("k"), None).map(_._1) shouldBe Some("d")
    BrowsePage.facet(None, None, Some("k"), Some("g")).map(_._1) shouldBe Some("k")
    BrowsePage.facet(None, None, None, Some("g")).map(_._1) shouldBe Some("g")
    BrowsePage.facet(None, None, None, None) shouldBe None
  }

  "the read-model pages" should "answer 503, never a smaller page, for what could not be read" in {
    DebugReadModelController.screeningsReply("f1", None).header.status shouldBe 503
    DebugReadModelController.screeningsReply("f1", Some(Nil)).header.status shouldBe 200
    DebugReadModelController.dumpReply(None, models.Country.all.head, "src")(_ => play.twirl.api.Html("page")).header.status shouldBe 503
  }

  "the debug row details" should "answer 404 for no row and 503 for an enrichment log that could not be read" in {
    val page = (_: models.StoredMovieRecord, _: Seq[SourceAttemptStatus]) => play.twirl.api.Html("row")
    DebugController.detailsReply(None, None)(page).header.status shouldBe 404
  }

  "naming a film for TMDB" should "ask each unnamed film once, in its country's language" in {
    AgentJudgedCards.languageOf("zz") shouldBe java.util.Locale.UK
    AgentJudgedCards.languageOf(models.Country.all.head.code) shouldBe models.Country.all.head.language
    AgentJudgedCards.named(Nil, Map.empty) shouldBe Nil
  }

  it should "title only the films the names answer for, asking for each unnamed film once" in {
    val cc      = models.Country.all.head.code
    val unnamed = services.review.DigestItem(cc, "v", "raw", services.review.FilmRef.tmdb(TmdbId(7)), None, None, "2026-10-23", "")
    val asked   = scala.collection.mutable.Buffer.empty[Seq[(TmdbId, String)]]
    val names   = new FilmNames { def of(films: Seq[(TmdbId, String)]) = { asked += films; Map((TmdbId(7), cc) -> "Seven (1995)") } }
    val cards   = new AgentJudgedCards(names)
    cards.nameFilms(Seq(unnamed, unnamed.copy(venue = "w"))).map(_.filmTitle) shouldBe Seq(Some("Seven (1995)"), Some("Seven (1995)"))
    asked.toSeq shouldBe Seq(Seq((7, cc)))
    new AgentJudgedCards(new TmdbFilmNames(None)).nameFilms(Seq(unnamed)) shouldBe Seq(unnamed)
  }

  "the review page's choice" should "hide the answered clusters unless asked, list the first `limit`, and count both" in {
    import models.ListingKey
    import services.review.ReviewCluster
    def cluster(title: String) = ReviewCluster(models.Country.Germany, Seq(ListingKey.Native("Muza", s"https://muza/$title", title)), None, 0.2,
      services.identity.measures.ResolverDecision.Basis.BelowThreshold, Nil, answer = services.review.ClusterAnswer.Own, Nil)
    val (a, b, c) = (cluster("a"), cluster("b"), cluster("c"))
    val selected  = Seq(a, b, c).map(_ -> None)
    val answered  = Set(a.id)
    val hidden    = ReviewCardsPage.choose(selected, cluster => answered(cluster.id), showAnswered = AnsweredCards.Hidden, limit = 1)
    hidden.shown.map(_._1) shouldBe Seq(b)
    (hidden.open, hidden.answeredHidden, hidden.answered) shouldBe ((2, 1, 1))
    val all = ReviewCardsPage.choose(selected, cluster => answered(cluster.id), showAnswered = AnsweredCards.Shown, limit = 5)
    all.shown.map(_._1) shouldBe Seq(a, b, c)
    (all.open, all.answeredHidden, all.answered) shouldBe ((3, 0, 1))
  }

  "a deep-link fallback's note" should "warn, naming the namesake, when one plays in the city, and only inform for an ended run" in {
    val city = models.City.all.head
    val ended = FilmDeepLinks.fallbackNote(city, "slug='x'", CardId("f1"), None)
    ended.fault shouldBe false
    ended.message shouldBe s"film deep-link to a film with no live ${city.slug} schedule (ended run), served without showtimes: slug='x' filmId=f1"
    val split = FilmDeepLinks.fallbackNote(city, "slug='x'", CardId("f1"), Some(CardId("f2")))
    split.fault shouldBe true
    split.message should (include("namesake=f2") and include("filmId=f1") and include("slug='x'"))
  }

  "a namesake deep-link fallback" should "log at WARN, the page handling it, and an ended run at INFO" in {
    val city   = models.City.all.head
    val events = tools.LogCapture.capture(classOf[FilmDeepLinks].getName, Some(ch.qos.logback.classic.Level.INFO)) {
      FilmDeepLinks.log(FilmDeepLinks.fallbackNote(city, "slug='x'", CardId("f1"), Some(CardId("f2"))))
      FilmDeepLinks.log(FilmDeepLinks.fallbackNote(city, "slug='x'", CardId("f1"), None))
    }
    events.map(_.getLevel.toString) shouldBe Seq("WARN", "INFO")
  }
}

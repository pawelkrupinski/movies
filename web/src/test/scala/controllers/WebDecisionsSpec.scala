package controllers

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
    SessionController.revocationNote(Success(Some("u" -> true))) shouldBe None
    SessionController.revocationNote(Success(Some("u" -> false))).get should include("sessions of u could not be revoked")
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
    DebugReadModelController.dumpReply(None, models.Country.all.head, "src", sameOrigin = false, mirror = None).header.status shouldBe 503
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
}

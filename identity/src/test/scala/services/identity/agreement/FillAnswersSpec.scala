package services.identity.agreement

import models.TmdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.{FilmTable, ForwardingIdentityLookups, IdentityLookups}
import services.identity.vocabulary.{Answer, Dependency, Question}
import services.movies.SingleCountryNormalizer
import ratchets.testsupport.ThePoint.thePoint

import scala.collection.mutable

/** What a cluster's fill reads besides its evidence nodes ([[FillAnswers]]): the question memory's say, and whether a
 *  record is dated by its year alone, its day still to be read. */
class FillAnswersSpec extends AnyFlatSpec with Matchers {
  private val film = TmdbId(5)

  /** TMDB's lookups, the day of every film `day`. */
  private def tmdbWith(day: Answer[Option[java.time.LocalDate]]): IdentityLookups =
    new ForwardingIdentityLookups(new FilmTable(Nil, SingleCountryNormalizer.titleNormalizer)) {
      override def releaseDay(id: TmdbId): Answer[Option[java.time.LocalDate]] = day
    }
  private def venues: IdentityLookups = new FilmTable(Nil, SingleCountryNormalizer.titleNormalizer)

  private def fillOver[A](attempted: Boolean, day: Answer[Option[java.time.LocalDate]] = Answer.Known(None))(f: (FillAnswers, mutable.Map[Dependency, Long]) => A): A = {
    val receipt = mutable.Map.empty[Dependency, Long]
    KeySourceFixture.decided(KeySourceFixture.over(venues, Some(tmdbWith(day)), attempted))(held => f(new FillAnswers(held, receipt), receipt))
  }

  "a question" should "be attempted as the question memory says" in {
    val question = Question.Record(film)
    thePoint {
      (fillOver(attempted = true)((fill, _) => fill.attempted(question)), fillOver(attempted = false)((fill, _) => fill.attempted(question))) shouldBe ((true, false))
    }
  }

  "a record dated by its year alone" should "be undated while its day is not answered and its read not attempted, the attempt noted in the receipt" in {
    val unanswered = Answer.Unknown
    val dated      = Answer.Known(Some(java.time.LocalDate.of(2026, 12, 5)))
    val noted      = Dependency.Attempted(Question.Record(film))
    val results = Seq(
      fillOver(attempted = false, unanswered)((fill, receipt) => (fill.undated(film), receipt.get(noted).contains(Dependency.digest(Dependency.AttemptNotMade)))),
      fillOver(attempted = true, unanswered)((fill, receipt) => (fill.undated(film), receipt.get(noted).contains(Dependency.digest(Dependency.AttemptMade)))),
      fillOver(attempted = false, dated)((fill, _) => (fill.undated(film), true)))
    thePoint {
      results shouldBe Seq((true, true), (false, true), (false, true))
    }
  }
}

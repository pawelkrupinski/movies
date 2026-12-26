package services.identity.agreement

import java.util.concurrent.atomic.AtomicInteger

import models.{ImdbId, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.Film
import services.identity.vocabulary.{Answer, CatalogueAnswers, PosterAnswers, PosterQuestion, Question, VoterFamily}

/** One apply's snapshot: each question's first answer is every reader's, until the question is asked again; a family not asked has no answer. */
class AgreementSnapshotSpec extends AnyFlatSpec with Matchers {
  private val klondike = Film("Klondike", None, Nil, Some(2022), Some(100), None, None, None)
  private val record   = SourceRecord(klondike, Map("imdb" -> "tt1"))
  private val catalogue = new CatalogueAnswers {
    def linked(page: String) = Answer.Known(Nil)
    def mapped(id: services.identity.vocabulary.CatalogueId) = Answer.Known(Nil)
  }
  private val poster = PosterQuestion.Venue("https://poster")

  /** A snapshot of Imdb's family holding `klondike`, its poster source counting how often `unread` is asked. */
  private def snapshot(asked: AtomicInteger, stale: Set[PosterQuestion] = Set.empty) = {
    val held    = new HeldPosters(Map.empty, Map.empty, stale = stale)
    val posters = new PosterAnswers {
      def venue(url: String)                                 = held.venue(url)
      def film(tmdbId: TmdbId)                               = held.film(tmdbId)
      override def unread(question: PosterQuestion): Boolean = { asked.incrementAndGet(); held.unread(question) }
      override def fresh(question: PosterQuestion): Boolean  = held.fresh(question)
    }
    val imdb = new HeldFamilyAnswers(VoterFamily.Imdb, Map("tt1" -> record), programmes = Map("muza" -> Seq(Showing("Klondike", services.identity.vocabulary.ScreeningDays.None))))
    new AgreementSnapshot(Map(VoterFamily.Imdb -> imdb), posters, catalogue, _ => Answer.Known(Some(TmdbId(1))))
  }

  "a family's question named as a verdict names it" should "read each kind of answer, and none for a family not asked or a question of no kind" in {
    val held = snapshot(new AtomicInteger)
    held.answerOf(VoterFamily.Imdb, "title|Klondike") shouldBe Some(Answer.Known(Seq(SourceHit("tt1", "Klondike", None, Some(2022)))))
    held.answerOf(VoterFamily.Imdb, "director|Anyone") shouldBe Some(Answer.Known(Nil))
    held.answerOf(VoterFamily.Imdb, "record|tt1") shouldBe Some(Answer.Known(Some(record)))
    held.answerOf(VoterFamily.Imdb, "showing|muza").map(_.isInstanceOf[Answer.Known[?]]) shouldBe Some(true)
    held.answerOf(VoterFamily.Imdb, "poster|x") shouldBe None
    held.answerOf(VoterFamily.Wiki, "title|Klondike") shouldBe None
  }

  "a family's freshness" should "be told for a family asked, and NotAsked for one that was not" in {
    val held = snapshot(new AtomicInteger)
    held.freshOf(VoterFamily.Imdb, "title|Klondike") shouldBe AgreementSnapshot.Freshness.Fresh
    held.freshOf(VoterFamily.Wiki, "title|Klondike") shouldBe AgreementSnapshot.Freshness.NotAsked
  }

  "the programmes a site lists" should "be that family's answers, none where no family lists them" in {
    val held = snapshot(new AtomicInteger)
    held.programmes(Some(VoterFamily.Imdb)).map(_.family) shouldBe Some(VoterFamily.Imdb)
    held.programmes(Some(VoterFamily.Wiki)) shouldBe None
    held.programmes(None) shouldBe None
  }

  "a poster given up on" should "be read once from its source, and again once asked again" in {
    val asked = new AtomicInteger
    val held  = snapshot(asked)
    (held.posters.unread(poster), held.posters.unread(poster)) shouldBe (false, false)
    asked.get shouldBe 1
    held.refetched(Seq(Question.Poster(poster)))
    held.posters.unread(poster)
    asked.get shouldBe 2
    held.refetched(Seq(Question.Find(ImdbId("tt1"))))
    held.posters.unread(poster)
    asked.get shouldBe 2
  }

  "the finds, posters and catalogue" should "be held under their questions, with no TMDB lookups where none were given" in {
    val held = snapshot(new AtomicInteger)
    held.tmdbOf(ImdbId("tt1")) shouldBe Answer.Known(Some(TmdbId(1)))
    held.tmdb shouldBe None
    held.catalogue.linked("page") shouldBe Answer.Known(Nil)
    held.posters.fresh(poster) shouldBe true
  }
}

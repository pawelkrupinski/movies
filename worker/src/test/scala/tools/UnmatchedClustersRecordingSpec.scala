package tools

import models.TmdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity._
import services.identity.measures._
import services.identity.vocabulary.{Answer, CandidateQuery, DetailFacts, Hit, ProseWords}
import tools.ThePoint.thePoint

/** A capture's recording gives every answer it noted again, never its live source asked anew: its rounds decide over
 *  what the file holds and the replay reads (Identity capture #2079, UK: a capture that replayed to other takes, now
 *  and then). */
class UnmatchedClustersRecordingSpec extends AnyFlatSpec with Matchers {
  /** A live source that answers each question once, then fails it: a host timing out on a later round. */
  private final class AnswersOnce extends IdentityLookups {
    private val asked = java.util.concurrent.ConcurrentHashMap.newKeySet[Any]()
    private def once[A](question: Any, answer: A): Answer[A] =
      if (asked.add(question)) Answer.Known(answer) else Answer.Unknown
    val overviewed: ProseWords = ProseWords.ofProse(Seq("A Digger in the Desert"))
    override def hasDetail(listing: Listing): Boolean                    = false
    override def detail(listing: Listing): Answer[Option[DetailFacts]]   = once(listing.key, None)
    override def candidates(query: CandidateQuery): Answer[Seq[Hit]]     = once(query, Nil)
    override def film(tmdbId: TmdbId): Answer[Option[Film]] = once(("film", tmdbId), None)
    override def cast(tmdbId: TmdbId): Answer[Option[Seq[String]]]          = once(("cast", tmdbId), Some(Seq("Tom Cruise")))
    override def overview(tmdbId: TmdbId): Answer[Option[ProseWords]]       = once(("overview", tmdbId), Some(overviewed))
  }

  "A capture's recording" should "give an answer again when its live source fails the question on a later round" in {
    val live      = new AnswersOnce
    val recording = new UnmatchedClusters.Recording(live)
    val query     = CandidateQuery.Title("Digger")
    thePoint {
      Seq.fill(2)((recording.overview(TmdbId(1248832)), recording.cast(TmdbId(1248832)), recording.film(TmdbId(1248832)), recording.candidates(query))) shouldBe
        Seq.fill(2)((Answer.Known(Some(live.overviewed)), Answer.Known(Some(Seq("Tom Cruise"))), Answer.Known(None), Answer.Known(Nil)))
    }
  }

  it should "leave a question its source never answered unknown, and ask it again" in {
    val recording = new UnmatchedClusters.Recording(new IdentityLookups {
      private var asks = 0
      override def hasDetail(listing: Listing): Boolean                    = false
      override def detail(listing: Listing): Answer[Option[DetailFacts]]   = Answer.Unknown
      override def candidates(query: CandidateQuery): Answer[Seq[Hit]]     = Answer.Unknown
      override def film(tmdbId: TmdbId): Answer[Option[Film]] = Answer.Unknown
      override def overview(tmdbId: TmdbId): Answer[Option[ProseWords]]       = { asks += 1; if (asks > 1) Answer.Known(None) else Answer.Unknown }
    })
    thePoint {
      Seq(recording.overview(TmdbId(7)), recording.overview(TmdbId(7)), recording.overview(TmdbId(7))) shouldBe Seq(Answer.Unknown, Answer.Known(None), Answer.Known(None))
    }
  }
}

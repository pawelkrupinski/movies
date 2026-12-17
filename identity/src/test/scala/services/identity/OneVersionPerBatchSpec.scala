package services.identity

import models.TmdbId
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.{Film, Listing}
import services.identity.vocabulary.{Answer, AnswersChanged, CandidateQuery, DetailFacts, Hit, Question, TitleDecorations}
import services.movies.SingleCountryNormalizer
import tools.IndependentCases

import scala.collection.mutable
import tools.ThePoint.thePoint

/**
 * One model batch reads one version of every answer (docs/design/resolver-answer-snapshot.md, stage 2): a record filed
 * while a batch runs -- the context read it unanswered, a region asked it again and found it filed -- is read by
 * every reader of the batch as the first read did, and reaches the model as the next batch's event, which moves it to
 * what a whole resolve over the filed answers decides. At the base, the corpus context and a region each asked it,
 * and held two versions (Main #2712, #2716, #2717: 359 UK records stayed gaps, a wrong take).
 */
class OneVersionPerBatchSpec extends AnyFlatSpec with Matchers {

  private val normalizer  = SingleCountryNormalizer.titleNormalizer
  private val calibration = IdentityCalibration.fromResource("services/identity/test-calibration.json").get
  private val Seeds       = 1L to 12L

  /** `inner`'s answers, every record and search filed only after it was first asked: its first ask is not answered
   *  yet, every later one is -- a filing landing mid-batch. Every answer it hands out is noted, by question. */
  private final class FiledMidBatch(inner: IdentityLookups) extends ForwardingIdentityLookups(inner) {
    val handed = mutable.LinkedHashMap.empty[Question, mutable.LinkedHashSet[Answer[?]]]
    private val announced = mutable.HashSet.empty[Question]
    private val serial    = new tools.concurrent.SerialRunner
    private def filed[A](question: Question)(answer: => Answer[A]): Answer[A] = serial.run {
      val first = !handed.contains(question)
      val handedOut = if (first) Answer.Unknown else answer
      handed.getOrElseUpdate(question, mutable.LinkedHashSet.empty) += handedOut
      handedOut
    }
    override def candidates(query: CandidateQuery): Answer[Seq[Hit]] = filed(Question.Candidate(query))(inner.candidates(query))
    override def film(tmdbId: TmdbId): Answer[Option[Film]]            = filed(Question.FilmRecord(tmdbId))(inner.film(tmdbId))
    override def detail(listing: Listing): Answer[Option[DetailFacts]] = inner.detail(listing)
    /** The questions whose filing landed after their first read and that no batch was told of yet: the next batch's
     *  events. */
    def filings(): AnswersChanged = serial.run {
      val fresh = handed.keySet.toSet -- announced
      announced ++= fresh
      AnswersChanged(fresh.collect { case Question.Candidate(query) => query }, fresh.collect { case Question.FilmRecord(id) => id })
    }
  }

  /** A model told its whole corpus in one batch, records filed while it reads. */
  private def batched(seed: Long): (GeneratedIdentityCorpus, FiledMidBatch, IncrementalResolver) = {
    val corpus  = GeneratedIdentityCorpus.standard(seed, normalizer)
    val lookups = new FiledMidBatch(corpus.lookups)
    val model   = new IncrementalResolver(lookups, normalizer, calibration, decorations = TitleDecorations.None)
    model.batch(seen = corpus.listings)
    (corpus, lookups, model)
  }

  private def twoVersions(seed: Long): Option[String] = {
    val (_, lookups, _) = batched(seed)
    lookups.handed.collectFirst { case (question, versions) if versions.size > 1 =>
      s"seed $seed: $question read as ${versions.mkString(" and ")} in one batch" }
  }

  private def notWoken(seed: Long): Option[String] = {
    val (corpus, lookups, model) = batched(seed)
    // Each batch's filings are the next's events; a record a filing newly names is first read, and filed, in that one.
    Iterator.continually(lookups.filings()).takeWhile(!_.isEmpty).take(10).foreach(changed => model.batch(answered = changed))
    val whole = IdentityResolver.resolveWith(corpus.listings, corpus.lookups, normalizer, calibration, IdentityResolver.Mutation.None,
      decorations = TitleDecorations.None)
    Option.when(ResolutionSignature.of(model) != ResolutionSignature.of(whole))(s"seed $seed: the filings' batch decides otherwise than a whole resolve")
  }

  "a model batch" should "read one version of every answer, however its filings land while it runs" in {
    thePoint {
      IndependentCases.flatMap(Seeds)(twoVersions) shouldBe empty
    }
  }

  "the filings that landed during a batch" should "move the model, as the next batch's events, to what a whole resolve decides" in {
    thePoint {
      IndependentCases.flatMap(Seeds)(notWoken) shouldBe empty
    }
  }
}

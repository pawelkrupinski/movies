package services.identity

import models.Helios
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.vocabulary.{CandidateQuery, Question, TitleDecorations}
import services.movies.SingleCountryNormalizer

/** What the model says of what it holds: its listings by venue, how many, its families' questions and which gaps are open. */
class IncrementalResolverCountsSpec extends AnyFlatSpec with Matchers {
  import FilmTable.{F, listing}

  private val normalizer  = SingleCountryNormalizer.titleNormalizer
  private val calibration = IdentityCalibration.fromResource("services/identity/test-calibration.json").get
  private val lalka       = listing(Helios, "Lalka")
  private val coraline    = listing(models.Multikino, "Coraline")
  private val lookups     = new FilmTable(Seq(F(1, "Lalka", 1968, "Wojciech Has", 159)), normalizer)

  private def model = new IncrementalResolver(lookups, normalizer, calibration, decorations = TitleDecorations.None, store = new InMemoryIdentityModelStore)

  "a model" should "hold the listings it was handed, by venue, and count its families and listings" in {
    val held = model
    held.batch(seen = Seq(lalka, coraline))
    held.heldAt(lalka.key.venue) shouldBe Set(lalka.key)
    held.heldAt("Nowhere") shouldBe empty
    (held.familyCount, held.heldCount) shouldBe ((2, 2))
    held.held(lalka.key) shouldBe Some(lalka)
    held.familyQuestions.map(_._2.flatMap(_.members.map(_.rawTitle)).toSet).toSet shouldBe Set(Set("Lalka"), Set("Coraline"))
  }

  it should "forget a listing that is gone, and answer for one it does not hold" in {
    val held = model
    held.batch(seen = Seq(lalka, coraline))
    held.batch(gone = Seq(lalka.key, lalka.key))
    held.heldAt(lalka.key.venue) shouldBe empty
    (held.familyCount, held.heldCount) shouldBe ((1, 1))
    held.held(lalka.key) shouldBe None
  }

  it should "hold open the questions its nodes ask that no answer closed" in {
    val corpus = GeneratedIdentityCorpus.standard(3L, normalizer)
    val held   = new IncrementalResolver(FillingLookups.seeded(corpus.lookups, 3L), normalizer, calibration, decorations = TitleDecorations.None, store = new InMemoryIdentityModelStore)
    held.batch(seen = corpus.listings)
    val open = held.gaps.queries.map(Question.Candidate(_)) ++ held.gaps.films.map(Question.FilmRecord(_))
    open should not be empty
    open.foreach(question => held.holdsOpen(question) shouldBe true)
    held.holdsOpen(Question.Candidate(CandidateQuery.Title("a title no node asked"))) shouldBe false
  }
}

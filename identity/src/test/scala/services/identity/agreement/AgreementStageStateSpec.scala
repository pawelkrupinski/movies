package services.identity.agreement

import models.{KinoMuza, ListingKey}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.{FilmTable, IdentityCalibration, ModelResolution, NoFilmLookups}
import services.identity.measures.{Listing, ResolverDecision}
import services.identity.staging.StagingEvent
import services.identity.vocabulary.{Answer, Question, VoterFamily}
import ratchets.testsupport.ThePoint.thePoint
import services.movies.SingleCountryNormalizer

/** What the agreement stage keeps between its applies — its backlog, the version it was loaded at, which waits it
 *  tells the staging screen, how often and how far it validates the kept verdicts, which attempts it reads again — and
 *  the pure shapes it stores and reports. */
class AgreementStageStateSpec extends AnyFlatSpec with Matchers {
  import KlondikeFamilies.agreeing
  private val bare       = FilmTable.listing(KinoMuza, "Klondike", year = Some(2022))
  private val resolution = ModelResolution.of(ResolverDecision(Seq(bare.key), None, 0.7, ResolverDecision.Basis.BelowThreshold, Nil)())
  private def listingOf(key: ListingKey): Option[Listing] = Option.when(key == bare.key)(bare)

  private def stage(rtAnswered: Boolean = true, metrics: AgreementStage.Metrics = AgreementStage.Metrics.Silent,
                    staging: Option[Seq[StagingEvent] => Unit] = None, every: Int = AgreementStage.FullValidationEvery,
                    budget: Int = AgreementStage.FullValidationBudget, pressed: () => Boolean = () => false,
                    attempted: Question => Boolean = _ => false, givenUp: Question => Boolean = _ => true): AgreementStage =
    AgreementStageFixture(agreeing(rtAnswered), NoFilmLookups, SingleCountryNormalizer.titleNormalizer, IdentityCalibration.resolver,
      tmdbOf = _ => Answer.Known(None), new InMemoryAgreementVerdicts, metrics = metrics, clock = _root_.tools.SpecClock.Pinned,
      staging = staging, changes = _ => Some(Set.empty), fullValidationEvery = every, fullValidationBudget = budget, pressed = pressed,
      attempted = attempted, givenUp = givenUp)

  "a stage never applied" should "have no backlog" in {
    stage().backlog shouldBe false
  }

  "a stage" should "keep the version of its first apply as the one its verdicts were loaded at" in {
    val s = stage()
    s.apply(resolution, listingOf, version = 1)
    s.apply(resolution, listingOf, version = 2)
    s.loadedAt shouldBe Some(1L)
  }

  it should "tell the staging screen nothing of an apply that moved no wait" in {
    val told = scala.collection.mutable.ArrayBuffer.empty[Seq[StagingEvent]]
    val s    = stage(staging = Some(events => told += events))
    s.apply(resolution, listingOf, version = 1)
    s.apply(resolution, listingOf, version = 2)
    told.toSeq shouldBe Nil
  }

  /** `applies` consecutive reading applies (a new version each) of one Klondike cluster at each of `venues`: after each, how many kept
   *  verdicts its full validation read again and where the next validation resumes; and how many verdicts the stage held. */
  private def validation(venues: Seq[models.Cinema], applies: Int, every: Int, budget: Int, pressed: Int => Boolean = _ => false) = {
    val reads     = scala.collection.mutable.ArrayBuffer.empty[Int]
    var applying  = 0
    val listings  = venues.map(venue => FilmTable.listing(venue, "Klondike", year = Some(2022)))
    val model     = ModelResolution.of(listings.map(l => ResolverDecision(Seq(l.key), None, 0.7, ResolverDecision.Basis.BelowThreshold, Nil)())*)
    val byKey     = listings.map(l => l.key -> l).toMap
    val s = AgreementStageFixture(agreeing(), NoFilmLookups, SingleCountryNormalizer.titleNormalizer, IdentityCalibration.resolver,
      tmdbOf = _ => Answer.Known(None), new InMemoryAgreementVerdicts, metrics = applied => reads += applied.validated,
      clock = _root_.tools.SpecClock.Pinned, changes = _ => Some(Set.empty), fullValidationEvery = every, fullValidationBudget = budget,
      pressed = () => pressed(applying))
    val resumes = (1 to applies).map { i => applying = i; s.apply(model, byKey.get, version = i.toLong); s.validatedFrom }
    (s.pipeline.heldCount, reads.toSeq, resumes)
  }

  "the full validation" should "read the next window of the kept verdicts each time it comes round, from the start once it has read them all" in {
    val two = Seq(KinoMuza, models.Multikino)
    // (verdicts held, what each of six applies read again, where the validation resumed after it); an apply before any verdict is kept reads none
    validation(two, 6, every = 1, budget = 1) shouldBe ((2, Seq(0, 1, 1, 1, 1, 1), Seq(1, 2, 1, 2, 1, 2)))
    validation(two, 6, every = 1, budget = 2) shouldBe ((2, Seq(0, 2, 2, 2, 2, 2), Seq(2, 2, 2, 2, 2, 2)))
    thePoint {
      validation(two, 6, every = 1, budget = 3) shouldBe ((2, Seq(0, 2, 2, 2, 2, 2), Seq(3, 3, 3, 3, 3, 3)))
    }
  }

  it should "come round once in `every` applies" in {
    val two = Seq(KinoMuza, models.Multikino)
    validation(two, 6, every = 2, budget = 1) shouldBe ((2, Seq(0, 1, 0, 1, 0, 1), Seq(0, 1, 1, 2, 2, 1)))
  }

  it should "wait out the heap's pressure and come round at the first apply after it" in {
    val two = Seq(KinoMuza, models.Multikino)
    validation(two, 6, every = 1, budget = 1, pressed = _ => true) shouldBe ((2, Seq(0, 0, 0, 0, 0, 0), Seq(0, 0, 0, 0, 0, 0)))
    validation(two, 6, every = 2, budget = 1, pressed = i => i == 2 || i == 3) shouldBe ((2, Seq(0, 0, 0, 1, 0, 1), Seq(0, 0, 0, 1, 1, 2)))
  }

  "the verdicts an apply reports" should "be those that are no correction's" in {
    val kept = Seq(StoredVerdict("a", 1L, Map.empty, None, "r"), StoredVerdict("b", 1L, Map.empty, None, "r"),
      StoredVerdict("c", 1L, Map.empty, None, "r", correction = Some(StoredCorrection(None, None, waiting = false))))
    val applied = AgreementStage.Applied.of(Nil, Set.empty, 0, () => kept.iterator, "r", new AgreementPass(1L, 0), seconds = 0.5)
    applied.verdicts shouldBe 2
  }

  "a stored digest" should "tell where one part ends and the next begins" in {
    AgreementStage.digest(Seq("ab", "c")) should not be AgreementStage.digest(Seq("a", "bc"))
  }

  "the configuration a verdict's rules name" should "list the families, the identities, the programme site and the calibration, each apart" in {
    val families = Set(VoterFamily.Wiki, VoterFamily.Imdb)
    AgreementStage.configured(families, Seq(VoterFamily.Filmweb, VoterFamily.Imdb), Some(VoterFamily.RottenTomatoes), "cal") shouldBe
      s"imdb,wiki;filmweb,imdb;${VoterFamily.RottenTomatoes.label};cal"
    AgreementStage.configured(families, Nil, None, "cal") shouldBe "imdb,wiki;;;cal"
  }

  "an apply after a question was attempted" should "read again the verdicts whose receipt read it as not attempted, and only that apply" in {
    var tried = Set.empty[Question]
    val s     = stage(rtAnswered = false, attempted = q => tried(q), givenUp = _ => false)
    val asked = Question.Family(VoterFamily.RottenTomatoes, "title|Klondike")
    val D     = services.identity.vocabulary.Dependency
    s.apply(resolution, listingOf, version = 1)
    s.wanted should contain (asked)
    s.pipeline.verdicts.memo.put("seed", StoredVerdict("seed", 1L, Map(D.Attempted(asked) -> D.digest(D.AttemptNotMade)), None, s.decidedUnder))
    s.pipeline.verdicts.memo.check("seed", 1L, 1L)
    tried = Set(asked)
    s.apply(resolution, listingOf, version = 1)
    (s.pipeline.verdicts.memo.isChecked("seed"), s.attemptUnchecked) shouldBe ((false, 1))
    s.apply(resolution, listingOf, version = 2)   // the attempt stands, none new: nothing read again for it
    s.attemptUnchecked shouldBe 1
  }
}

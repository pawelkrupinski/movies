package services.identity.adapters

import services.agreementasks.{AgreementQuestionMetrics, IdentityAgreementMetrics}
import services.metrics.{ExpositionSamples, PrometheusExposition}
import io.prometheus.metrics.model.registry.PrometheusRegistry
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.agreement.AgreementStage
import services.identity.vocabulary.VoterFamily

/** The agreement's series read 0 from boot — a backlog asked and none at all look different from no data — and carry
 *  the stage's last pass and each question's outcome. */
class IdentityAgreementMetricsSpec extends AnyFlatSpec with Matchers {
  import PrometheusExposition.render
  import ExpositionSamples.sample

  "the agreement's series" should "read 0 from boot, before the stage or any question reports" in {
    val registry = new PrometheusRegistry()
    val metrics  = new IdentityAgreementMetrics(Nil, registry)
    metrics.stage("pl"); metrics.questions("pl")
    val text = render(registry)
    sample(text, "kinowo_worker_identity_agreement_clusters", """country="pl",state="waiting"""") shouldBe Some(0.0)
    sample(text, "kinowo_worker_identity_agreement_open_questions", """country="pl",family="tmdb-find"""") shouldBe Some(0.0)
    sample(text, "kinowo_worker_identity_agreement_answers_total", """country="pl",family="rt",outcome="failed"""") shouldBe Some(0.0)
    sample(text, "kinowo_worker_identity_agreement_clusters", """country="pl",state="poster-vetoed"""") shouldBe Some(0.0)
    sample(text, "kinowo_worker_identity_agreement_clusters", """country="pl",state="event"""") shouldBe Some(0.0)
    sample(text, "kinowo_worker_identity_agreement_taken", """as="poster",country="pl"""")
      .orElse(sample(text, "kinowo_worker_identity_agreement_taken", """country="pl",as="poster"""")) shouldBe Some(0.0)
    sample(text, "kinowo_worker_identity_agreement_open_questions", """country="pl",family="poster"""") shouldBe Some(0.0)
    sample(text, "kinowo_worker_identity_agreement_answers_total", """country="pl",family="poster",outcome="answered"""") shouldBe Some(0.0)
  }

  it should "carry the stage's last pass and each question's outcome" in {
    val registry = new PrometheusRegistry()
    val metrics  = new IdentityAgreementMetrics(Nil, registry)
    metrics.stage("pl").applied(AgreementStage.Applied(waiting = 40, verdicts = 12, agreed = 5, takenTmdb = 4, takenFallback = 1,
      open = Map(VoterFamily.Imdb -> 30, VoterFamily.RottenTomatoes -> 7), finds = 2, resolves = 9, seconds = 0.5,
      takenPoster = 3, posterVetoed = 2, posters = 11, events = 6))
    val questions = metrics.questions("pl")
    questions.enqueued("imdb", added = true); questions.enqueued("imdb", added = false)
    questions.asked("rt", AgreementQuestionMetrics.Answered); questions.asked("rt", AgreementQuestionMetrics.Nothing)
    val text = render(registry)
    sample(text, "kinowo_worker_identity_agreement_clusters", """country="pl",state="agreed"""") shouldBe Some(5.0)
    sample(text, "kinowo_worker_identity_agreement_taken", """as="tmdb",country="pl"""")
      .orElse(sample(text, "kinowo_worker_identity_agreement_taken", """country="pl",as="tmdb"""")) shouldBe Some(4.0)
    sample(text, "kinowo_worker_identity_agreement_open_questions", """country="pl",family="imdb"""") shouldBe Some(30.0)
    sample(text, "kinowo_worker_identity_agreement_open_questions", """country="pl",family="wiki"""") shouldBe Some(0.0)
    sample(text, "kinowo_worker_identity_agreement_open_questions", """country="pl",family="tmdb-find"""") shouldBe Some(2.0)
    sample(text, "kinowo_worker_identity_agreement_resolves_total", """country="pl"""") shouldBe Some(9.0)
    sample(text, "kinowo_worker_identity_agreement_taken", """as="poster",country="pl"""")
      .orElse(sample(text, "kinowo_worker_identity_agreement_taken", """country="pl",as="poster"""")) shouldBe Some(3.0)
    sample(text, "kinowo_worker_identity_agreement_clusters", """country="pl",state="poster-vetoed"""") shouldBe Some(2.0)
    sample(text, "kinowo_worker_identity_agreement_clusters", """country="pl",state="event"""") shouldBe Some(6.0)
    sample(text, "kinowo_worker_identity_agreement_open_questions", """country="pl",family="poster"""") shouldBe Some(11.0)
    sample(text, "kinowo_worker_identity_agreement_enqueued_total", """country="pl",family="imdb",result="duplicate"""") shouldBe Some(1.0)
    sample(text, "kinowo_worker_identity_agreement_answers_total", """country="pl",family="rt",outcome="nothing"""") shouldBe Some(1.0)
  }

  it should "export the backfill's incomplete count at 0 from boot, carry it down and keep it at 0 once done" in {
    val registry   = new PrometheusRegistry()
    val stage      = new IdentityAgreementMetrics(Nil, registry).stage("de")
    val incomplete = """country="de",state="incomplete""""
    def pass(left: Int) = AgreementStage.Applied(0, 0, 0, 0, 0, Map.empty, 0, 0, 0.0, incomplete = left)
    sample(render(registry), "kinowo_worker_identity_agreement_clusters", incomplete) shouldBe Some(0.0)
    stage.applied(pass(1597))
    sample(render(registry), "kinowo_worker_identity_agreement_clusters", incomplete) shouldBe Some(1597.0)
    stage.applied(pass(0))
    sample(render(registry), "kinowo_worker_identity_agreement_clusters", incomplete) shouldBe Some(0.0)
  }

  "the drift line" should "name the country, verdict, answer kind, question and both digests" in {
    val search = services.identity.vocabulary.Dependency.Lookup(services.identity.vocabulary.Dependency.Via.Tmdb,
      services.identity.vocabulary.Dependency.Aspect.Answer, services.identity.vocabulary.Question.Candidate(services.identity.vocabulary.CandidateQuery.Title("dune")))
    IdentityAgreementMetrics.drift("uk", services.identity.vocabulary.Memo.Moved("c7", search, 5L, None)).shouldBe(
      s"identity agreement validation drifted: country=uk verdict=c7 kind=lookup-tmdb-Answer-Candidate " +
        s"question=${services.identity.vocabulary.Dependency.encode(search)} recorded=5 reread=none")
  }

  private val search = services.identity.vocabulary.Dependency.Lookup(services.identity.vocabulary.Dependency.Via.Tmdb,
    services.identity.vocabulary.Dependency.Aspect.Answer, services.identity.vocabulary.Question.Candidate(services.identity.vocabulary.CandidateQuery.Title("dune")))

  "a drifted validation" should "add one count and one WARN line per drifted verdict, carrying the alert's fields" in {
    val registry = new PrometheusRegistry()
    val stage    = new IdentityAgreementMetrics(Nil, registry).stage("uk")
    val moved    = Seq(services.identity.vocabulary.Memo.Moved("c7", search, 5L, None), services.identity.vocabulary.Memo.Moved("c7", search, 6L, Some(7L)),
      services.identity.vocabulary.Memo.Moved("c9", search, 8L, Some(9L)))
    val events = tools.LogCapture.thisThread("services.agreementasks.IdentityAgreementMetrics")(
      stage.applied(AgreementStage.Applied(0, 0, 0, 0, 0, Map.empty, 0, 0, 0.0, validated = 4, driftedReads = moved)))
    sample(render(registry), "kinowo_worker_identity_agreement_validated_total", """country="uk",result="drifted"""") shouldBe Some(2.0)
    events.map(_.getLevel.toString) shouldBe Seq("WARN", "WARN")
    events.map(_.getFormattedMessage) shouldBe Seq(
      IdentityAgreementMetrics.drift("uk", moved(0)), IdentityAgreementMetrics.drift("uk", moved(2)))
    events.head.getFormattedMessage should (include("country=uk") and include("verdict=c7") and include("kind=lookup-tmdb-Answer-Candidate") and
      include("question=") and include("recorded=5") and include("reread=none"))
  }

  it should "log and count nothing when no read moved" in {
    val registry = new PrometheusRegistry()
    val stage    = new IdentityAgreementMetrics(Nil, registry).stage("uk")
    val events   = tools.LogCapture.thisThread("services.agreementasks.IdentityAgreementMetrics")(
      stage.applied(AgreementStage.Applied(0, 0, 0, 0, 0, Map.empty, 0, 0, 0.0, validated = 4)))
    events shouldBe empty
    sample(render(registry), "kinowo_worker_identity_agreement_validated_total", """country="uk",result="drifted"""") shouldBe Some(0.0)
  }

  "the drifted counter" should "be incremented at one site, the helper that also logs" in {
    val sources = tools.ScalaSourceScan.scalaFiles(tools.ScalaSourceScan.MainRoots).map(p => p -> java.nio.file.Files.readString(p))
    val bumps   = sources.filter(_._2.matches("(?s).*\"drifted\"\\)\\.inc\\(.*"))
    bumps.map(_._1.getFileName.toString) shouldBe Seq("IdentityAgreementMetrics.scala")
    val text = bumps.head._2
    "\"drifted\"\\)\\.inc\\(".r.findAllIn(text).size shouldBe 1
    val helper = text.substring(text.indexOf("private def recordDrifts"), text.indexOf("private val CorrectionPoster"))
    helper should (include("\"drifted\").inc(") and include("logDrift("))
    "logDrift\\(".r.findAllIn(text).size shouldBe 2 // the definition and the helper's one call
  }
}

package services.identity.agreement

import services.identity.{FilmTable, IdentityCalibration}
import services.identity.measures.Listing
import services.identity.measures.Film
import services.identity.vocabulary.{Answer, Question, VoterFamily}
import models.KinoMuza
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.movies.SingleCountryNormalizer

import scala.collection.mutable

/** A family's verdict over a cluster's listings is resolved once and handed back while everything its resolve read reads
 *  alike — noting what it read exactly as a fresh resolve does — and resolved again the moment any of it, an absence
 *  included, or the listings themselves, read otherwise. */
class FamilyVerdictsSpec extends AnyFlatSpec with Matchers {
  import FilmTable.listing

  private val normalizer = SingleCountryNormalizer.titleNormalizer
  private val klondike   = Film("Klondike", None, Nil, Some(2022), Some(100), Some(Seq("Maryna Er Gorbach")), None, None)
  private val held       = new HeldFamilyAnswers(VoterFamily.Imdb, Map("tt16315948" -> SourceRecord(klondike, Map("imdb" -> "tt16315948"))))
  private val bare       = Seq(listing(KinoMuza, "Klondike", year = Some(2022)))

  /** The family's answers as they stand now: what it holds is switched to file an answer. */
  private final class Filing(var now: FamilyAnswers) extends FamilyAnswers {
    val family: VoterFamily = now.family
    def titled(text: String): Answer[Seq[SourceHit]]     = now.titled(text)
    def directedBy(name: String): Answer[Seq[SourceHit]] = now.directedBy(name)
    def record(id: String): Answer[Option[SourceRecord]] = now.record(id)
    override def fresh(question: String): Boolean        = now.fresh(question)
  }

  private def verdicts = FamilyVerdicts.over(NoVenueDetails, normalizer, Map(VoterFamily.Imdb -> IdentityCalibration.resolver))

  /** The verdict, its receipt and its gaps, resolved afresh. */
  private def afresh(listings: Seq[Listing], answers: FamilyAnswers) = {
    val (asked, reads) = (mutable.Set.empty[Question], mutable.Map.empty[services.identity.vocabulary.Dependency, Long])
    (new FamilyIdentification(normalizer, IdentityCalibration.resolver).verdict(listings, FamilyResolveKeys.Source(AgreementEvidence.recording(answers, asked, reads), NoVenueDetails)), asked.toSet, reads.toMap)
  }
  private def through(kept: FamilyVerdicts, listings: Seq[Listing], answers: FamilyAnswers) = {
    val (asked, reads) = (mutable.Set.empty[Question], mutable.Map.empty[services.identity.vocabulary.Dependency, Long])
    (kept.verdict(listings, answers, asked, reads), asked.toSet, reads.toMap)
  }

  "A family's verdict" should "be handed back, read as a fresh resolve reads it, while every answer it read reads alike" in {
    val kept = verdicts
    val fresh = afresh(bare, held)
    fresh._1.answered.flatMap(_.pick).map(_.id) shouldBe Some("tt16315948")
    through(kept, bare, held) shouldBe fresh
    through(kept, bare, held) shouldBe fresh
    (kept.resolved, kept.handedBack) shouldBe ((1L, 1L))
  }

  it should "be resolved again once an answer it read is filed — an answer filed where none was too" in {
    val kept   = verdicts
    val filing = new Filing(new HeldFamilyAnswers(VoterFamily.Imdb, Map.empty, unanswered = true))
    through(kept, bare, filing)._1 shouldBe Answer.Unknown
    filing.now = held
    through(kept, bare, filing) shouldBe afresh(bare, held)
    (kept.resolved, kept.handedBack) shouldBe ((2L, 0L))
  }

  it should "note its gaps again as a fresh resolve would: a stale answer read is asked again" in {
    val kept   = verdicts
    val filing = new Filing(held)
    through(kept, bare, filing)._2 shouldBe empty
    filing.now = new HeldFamilyAnswers(VoterFamily.Imdb, Map("tt16315948" -> SourceRecord(klondike, Map("imdb" -> "tt16315948"))), stale = true)
    val again = through(kept, bare, filing)
    again shouldBe afresh(bare, filing.now)
    again._2 should not be empty
    kept.handedBack shouldBe 1L
  }

  it should "be resolved again over listings that moved, though their keys did not" in {
    val kept  = verdicts
    through(kept, bare, held)
    val moved = bare.map(_.copy(year = Some(1932)))
    through(kept, moved, held) shouldBe afresh(moved, held)
    (kept.resolved, kept.handedBack) shouldBe ((2L, 0L))
  }

  // The input gate reads many listings' questions, each a verdict resolve: the replay reads them side by side
  // (scripts.IdentityDrift's Worker), which one lock held across every resolve made one at a time.
  it should "resolve verdicts over other listings at once, each as a fresh resolve reads it" in {
    val kept  = verdicts
    val other = Seq(listing(KinoMuza, "Nosferatu", year = Some(1922)))
    atOnce(kept, Seq(bare, other)) shouldBe Seq(afresh(bare, held), afresh(other, held))
    kept.resolved shouldBe 2L
  }

  it should "check kept verdicts over other listings at once, each handed back as a fresh resolve reads it" in {
    val kept  = verdicts
    val other = Seq(listing(KinoMuza, "Nosferatu", year = Some(1922)))
    Seq(bare, other).foreach(through(kept, _, held))
    atOnce(kept, Seq(bare, other)) shouldBe Seq(afresh(bare, held), afresh(other, held))
    (kept.resolved, kept.handedBack) shouldBe ((2L, 2L))
  }

  /** `kept`'s verdicts over each of `clusters`, each on a thread of its own whose first answer read -- a resolve's or a
   *  kept verdict's check -- waits for the others': all read at the same moment, or none returns. */
  private def atOnce(kept: FamilyVerdicts, clusters: Seq[Seq[Listing]]) = {
    val meeting = new java.util.concurrent.CyclicBarrier(clusters.size)
    final class Meeting(inner: FamilyAnswers) extends FamilyAnswers {
      val family: VoterFamily = inner.family
      private val met = java.util.concurrent.ConcurrentHashMap.newKeySet[Long]() // the threads that have met
      private def meet(): Unit = if (met.add(Thread.currentThread().threadId())) { val _ = meeting.await(tools.SpecTimeouts.Io.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS) }
      def titled(text: String): Answer[Seq[SourceHit]]     = { meet(); inner.titled(text) }
      def directedBy(name: String): Answer[Seq[SourceHit]] = { meet(); inner.directedBy(name) }
      def record(id: String): Answer[Option[SourceRecord]] = { meet(); inner.record(id) }
      override def fresh(question: String): Boolean        = inner.fresh(question)
    }
    val answers = new Meeting(held)
    val pool    = java.util.concurrent.Executors.newFixedThreadPool(clusters.size)
    try clusters.map(listings => pool.submit(() => through(kept, listings, answers))).map(_.get(tools.SpecTimeouts.Run.toMillis, java.util.concurrent.TimeUnit.MILLISECONDS))
    finally { val _ = pool.shutdownNow() }
  }

  it should "be dropped once no apply used it for a while" in {
    val kept = verdicts
    through(kept, bare, held)
    (0 to FamilyVerdicts.KeptApplies).foreach(_ => kept.applied())
    through(kept, bare, held) shouldBe afresh(bare, held)
    (kept.resolved, kept.handedBack) shouldBe ((2L, 0L))
  }

  "A family's resolve" should "be decided over the answers it holds, each of its candidate rounds read whole, each answer once" in {
    val read   = mutable.ArrayBuffer.empty[HeldAnswers.Key[?]]
    val rounds = mutable.ArrayBuffer.empty[Seq[HeldAnswers.Key[?]]]
    val identification = new FamilyIdentification(normalizer, IdentityCalibration.resolver)
    val (verdict, holding) = HeldAnswers.rounds[FamilyResolveKeys.ResolveKey[?], Answer[FamilyVerdict]](_.map { key => read += key; key.readFrom(FamilyResolveKeys.Source(held, NoVenueDetails)) }) { now =>
      try identification.decided(bare, new FamilyResolveKeys.Held(held.family, now))
      catch { case unheld: HeldAnswers.Unheld => rounds += unheld.keys; throw unheld }
    }
    verdict shouldBe identification.verdict(bare, FamilyResolveKeys.Source(held, NoVenueDetails))
    verdict.answered.flatMap(_.pick).map(_.id) shouldBe Some("tt16315948")
    rounds.map(_.map(_.getClass.getSimpleName).distinct).toSeq shouldBe Seq(Seq("HasPage"), Seq("Titled"), Seq("Record"))
    read.toSeq shouldBe rounds.flatten.toSeq
    holding.keySet shouldBe read.toSet
  }
}

package services.identity.agreement

import models.KinoMuza
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.{FilmTable, IdentityCalibration, NoFilmLookups}
import services.identity.agreement.ClusterVerdicts.{Changes, Cluster, IndexChange, Outcome, Weighing}
import services.identity.agreement.StageWaits.ClusterWait
import services.identity.measures.Film
import services.identity.vocabulary.{Answer, Memo, Question, VoterFamily}
import services.movies.SingleCountryNormalizer
import ratchets.testsupport.ThePoint.thePoint

/** A cluster's verdict decided over the answers it reads ([[ClusterVerdicts.decided]]), each answer canned: the kept verdict
 *  standing, read again, or decided afresh, and what each does to the apply (its changes as a value). */
class ClusterVerdictsDecidedSpec extends AnyFlatSpec with Matchers {
  private val rules    = "rules-now"
  private val asked    = Question.Family(VoterFamily.Imdb, "stale")
  private val unreach  = Question.Family(VoterFamily.Wiki, "unreached")
  private val listings = Seq(FilmTable.listing(KinoMuza, "Klondike", year = Some(2022)))
  private val kept     = StoredVerdict("c", 7L, Map.empty, None, rules)
  private val nobody   = Weighing(Seq(VoterFamily.Imdb), _ => Noted(None), (_, _) => Noted(Answer.Known(None)))

  private def cluster(found: Option[StoredVerdict] = Some(kept), validates: Boolean = false, backfillLeft: Boolean = true,
                      waiting: Option[ClusterWait] = None, version: Long = 5L) =
    Cluster("c", listings, 7L, found, waiting, rules, version, 9L, 2026, validates, backfillLeft)

  /** The decision over answers canned by `canned`, the other keys read as a quiet cluster: no page, no year, every family unknown. */
  private def decide(cluster: Cluster, weighing: Weighing = nobody)(canned: PartialFunction[HeldAnswers.Key[?], Any]): Outcome =
    HeldAnswers.decided[HeldAnswers.Key[?], Outcome](read(canned.orElse(quiet), _))(ClusterVerdicts.decided(_, cluster, weighing))

  private def read(answers: PartialFunction[HeldAnswers.Key[?], Any], key: HeldAnswers.Key[?]): Any = key match {
    case HeldAnswers.AfterRound(inner, _) => read(answers, inner)
    case _                                => answers(key)
  }

  private val quiet: PartialFunction[HeldAnswers.Key[?], Any] = {
    case ReceiptKeys.Unreached                      => Set(unreach)
    case _: HeldLookups.HasPage                     => false
    case ResolveKeys.Year                           => None
    case ResolveKeys.NewShape                       => false
    case _: HeldAnswers.AllTried                    => false
    case _: ResolveKeys.AllGivenUp                  => false
    case ResolveKeys.Verdict(_)                     => Noted[Answer[FamilyVerdict]](Answer.Unknown, asked = Set(asked))
  }

  private val standing = Changes(cleanMet = false, backfill = false)

  "A kept verdict read clean" should "stand, its stale answers asked again only when the index read them again" in {
    val quietRead = decide(cluster()) { case ReceiptKeys.Clean => ReceiptKeys.Cleaned(clean = true, reread = false); case ReceiptKeys.Stale => Set(asked) }
    quietRead shouldBe Outcome(Some(kept), standing.copy(asked = Set(unreach), cleanMet = true))
    val reread = decide(cluster()) { case ReceiptKeys.Clean => ReceiptKeys.Cleaned(clean = true, reread = true); case ReceiptKeys.Stale => Set(asked) }
    reread shouldBe Outcome(Some(kept), standing.copy(asked = Set(unreach, asked), cleanMet = true))
  }

  it should "stand through the full validation while nothing drifted, noting what it read" in {
    val validation = Memo.Validation(3, 0)
    val outcome = decide(cluster(validates = true)) { case ReceiptKeys.Clean => ReceiptKeys.Cleaned(clean = true, reread = true); case ReceiptKeys.Stale => Set(asked); case ReceiptKeys.Verified => validation }
    outcome shouldBe Outcome(Some(kept), Changes(Set(asked, unreach), validation, cleanMet = true, backfill = false))
  }

  it should "be decided again, its validation noted, once the full validation found it drifted" in {
    val validation = Memo.Validation(3, 1)
    val outcome = decide(cluster(validates = true)) { case ReceiptKeys.Clean => ReceiptKeys.Cleaned(clean = true, reread = false); case ReceiptKeys.Verified => validation }
    outcome.verdict shouldBe None
    thePoint {
      outcome.changes shouldBe Changes(Set(unreach, asked), validation, cleanMet = true, backfill = false, resolves = 1,
        waiting = Some(Some(ClusterWait(7L, Set(asked)))))
    }
  }

  "A kept verdict the index read unclean" should "stand while it reads as it did, its stale answers asked, checked at the apply's version" in {
    val outcome = decide(cluster()) { case ReceiptKeys.Clean => ReceiptKeys.Cleaned(clean = false, reread = true); case ReceiptKeys.Stands => true; case ReceiptKeys.Stale => Set(asked) }
    outcome shouldBe Outcome(Some(kept), Changes(Set(asked, unreach), cleanMet = false, backfill = false, index = Some(IndexChange.Checked)))
  }

  it should "be decided again once it no longer reads as it did, with nothing met clean, spent or validated" in {
    val outcome = decide(cluster()) { case ReceiptKeys.Clean => ReceiptKeys.Cleaned(clean = false, reread = true); case ReceiptKeys.Stands => false }
    outcome shouldBe Outcome(None, Changes(Set(unreach, asked), Memo.Validation.None, cleanMet = false, backfill = false, resolves = 1,
      waiting = Some(Some(ClusterWait(7L, Set(asked))))))
  }

  "A verdict decided under other rules" should "stand as it was while the apply's backfill budget is spent, and spend it" in {
    val old     = kept.copy(rules = "rules-before")
    val outcome = decide(cluster(found = Some(old), backfillLeft = false)) (PartialFunction.empty)
    outcome shouldBe Outcome(Some(old), standing.copy(asked = Set(unreach), backfill = true))
  }

  it should "be decided again while the budget lasts, spending it" in {
    val old     = kept.copy(rules = "rules-before")
    val outcome = decide(cluster(found = Some(old))) (PartialFunction.empty)
    outcome.changes shouldBe Changes(Set(unreach, asked), Memo.Validation.None, cleanMet = false, backfill = true, resolves = 1,
      waiting = Some(Some(ClusterWait(7L, Set(asked)))))
  }

  "A cluster with no verdict held" should "be decided afresh without asking after unreached questions, spending no backfill" in {
    val outcome = decide(cluster(found = None)) (PartialFunction.empty)
    outcome.changes shouldBe Changes(Set(asked), Memo.Validation.None, cleanMet = false, backfill = false, resolves = 1,
      waiting = Some(Some(ClusterWait(7L, Set(asked)))))
  }

  "A cluster waiting on questions" should "keep the verdict that wait read until it is due, asking the gaps again" in {
    val read = kept.copy(rules = "other")
    val wait = ClusterWait(7L, Set(asked), blindAt = Some(9L), read = Some(read))
    decide(cluster(found = None, waiting = Some(wait))) (PartialFunction.empty) shouldBe
      Outcome(Some(read), standing.copy(asked = Set(asked)))
  }

  it should "not keep the wait of another shape of the cluster" in {
    val wait = ClusterWait(8L, Set(asked), read = Some(kept))
    decide(cluster(found = None, waiting = Some(wait)))(PartialFunction.empty).verdict shouldBe None
  }

  it should "be decided again once its gaps are answered, and again at once once it settled" in {
    val wait = ClusterWait(7L, Set(asked))
    val due  = decide(cluster(found = None, waiting = Some(wait))) { case ResolveKeys.AllAnswered(_) => true }
    due.changes.resolves shouldBe 1
    val settled = decide(cluster(found = None, waiting = Some(wait))) { case ResolveKeys.AllAnswered(_) => false; case HeldAnswers.AllTried(_) => true }
    settled.changes.resolves shouldBe 1
    decide(cluster(found = None, waiting = Some(wait))) { case ResolveKeys.AllAnswered(_) => false }.changes.resolves shouldBe 0
  }

  it should "read its blind fill again once something is filed, not before" in {
    val read = kept.copy(rules = "other")
    val wait = ClusterWait(7L, Set(asked), blindAt = Some(9L), read = Some(read))
    decide(cluster(found = None, waiting = Some(wait)))(PartialFunction.empty).changes.resolves shouldBe 0
    val filed = cluster(found = None, waiting = Some(wait)).copy(answersVersion = 10L)
    decide(filed)(PartialFunction.empty).changes.resolves shouldBe 1
  }

  "A cluster's inline asks" should "ask no more once the families answered, whatever gaps they noted" in {
    val known   = Answer.Known(FamilyVerdict(VoterFamily.Imdb, None))
    val read    = scala.collection.mutable.ListBuffer.empty[HeldAnswers.Key[?]]
    var verdict = Noted[Answer[FamilyVerdict]](Answer.Unknown, asked = Set(asked))
    val outcome = decide(cluster(found = None)) {
      case ResolveKeys.NewShape => true
      case key: InlineAsker.Asked => read += key; verdict = Noted(known, asked = Set(unreach)); true
      case _: ResolveKeys.Verdict => verdict
      case _: ResolveKeys.AllGivenUp => true
    }
    outcome.verdict.isDefined shouldBe true
    read.toSeq shouldBe Seq(InlineAsker.Asked(0, Set(asked)))
  }

  "A verdict agreed by a film database and review sites" should "name films, so no fill is read" in {
    val klondike = Film("Klondike", None, Nil, Some(2022), Some(100), Some(Seq("Maryna Er Gorbach")), None, None)
    val record   = SourceRecord(klondike, Map("imdb" -> "tt16315948"))
    val identification = new FamilyIdentification(SingleCountryNormalizer.titleNormalizer, IdentityCalibration.resolver)
    def verdict(family: VoterFamily) =
      Noted(identification.verdict(listings, FamilyResolveKeys.Source(new HeldFamilyAnswers(family, Map(family.label -> record)), NoFilmLookups)))
    val families = Seq(VoterFamily.Imdb, VoterFamily.Metacritic, VoterFamily.RottenTomatoes)
    var fills    = 0
    val weighing = Weighing(families, _ => Noted(None), (_, _) => { fills += 1; Noted(Answer.Known(None)) })
    val outcome  = decide(cluster(found = None), weighing) { case ResolveKeys.Verdict(family) => verdict(family) }
    outcome.verdict.flatMap(_.agreed).map(_.families) shouldBe Some(families.toSet)
    fills shouldBe 0
  }
}

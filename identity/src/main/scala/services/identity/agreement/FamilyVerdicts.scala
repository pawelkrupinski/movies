package services.identity.agreement

import scala.compiletime.asMatchable

import scala.collection.mutable

import models.ListingKey
import services.identity.measures.Listing
import services.identity.vocabulary.{Answer, Dependency, Question, VoterFamily}
import services.identity.{IdentityCalibration, IdentityLookups}
import services.titles.TitleNormalizer

/** Each family's verdict over a cluster's listings ([[FamilyIdentification.verdict]]), kept with everything its resolve read — each of
 *  the family's answers and each venue page, by the digest of what it read, nothing there yet too — and handed back while
 *  every one of them reads the same again. A take's correction read afresh because one family's answer was filed asked
 *  every other family's resolve again over the same listings: ~40% of a drift replay's CPU (PL, 2026-10-26 profile).
 *
 *  A kept verdict is the one a resolve now would make, never the stage's past standing in for it (identity-no-stickiness):
 *  it is keyed by its listings, compared whole, and handed back only once every answer the resolve read reads alike now —
 *  the resolve is a function of those and of the stage's fixed normaliser and calibrations. Handing it back notes what it
 *  read in the caller's receipt and gaps exactly as reading it afresh does ([[FamilyVerdicts.noted]]).
 *
 *  Kept for [[FamilyVerdicts.KeptApplies]] applies after its last use: a quiet production tick reads no verdict, so what a
 *  burst of applies (a boot, a settle) shares is dropped once it is over. What is kept is a concurrent map, read and written
 *  by the verdicts' threads side by side, no lock ([[verdict]]). */
private[agreement] final class FamilyVerdicts(sourceOf: FamilyAnswers => FamilyResolveKeys.Source, normalizer: TitleNormalizer,
                                             calibrations: Map[VoterFamily, IdentityCalibration]) {
  import FamilyVerdicts.*

  /** Each family's identification of a cluster, under the stage's normaliser and the family's calibration. */
  private val identifications: Map[VoterFamily, FamilyIdentification] =
    calibrations.map { case (family, calibration) => family -> new FamilyIdentification(normalizer, calibration) }
  private val kept    = new java.util.concurrent.ConcurrentHashMap[(VoterFamily, Seq[ListingKey]), Kept]
  private val applies = new java.util.concurrent.atomic.AtomicLong
  private val resolves, handBacks = new java.util.concurrent.atomic.LongAdder
  /** How many verdicts were resolved and how many handed back kept, since the stage was made. */
  private[agreement] def resolved: Long   = resolves.sum
  private[agreement] def handedBack: Long = handBacks.sum

  /** `answers`' family's verdict over `listings`, noting what it read in `asked` and `reads` ([[FamilyVerdicts.noted]]):
   *  what its resolve ended holding ([[FamilyIdentification.resolved]]), or what the kept one did.
   *  A verdict not kept is resolved, and a kept one checked against what it read, with nothing held, so verdicts over other
   *  listings are read side by side (the model's input gate reading many listings' questions at once: `scripts.IdentityDrift`'s
   *  replay), each reading the answers and a kept verdict's own immutable tape alone. Two callers resolving one verdict at
   *  once both keep it, alike: a function of its reads. */
  def verdict(listings: Seq[Listing], answers: FamilyAnswers, asked: mutable.Set[Question],
              reads: mutable.Map[Dependency, Long]): Answer[FamilyVerdict] = {
    val key    = (answers.family, listings.map(_.key))
    val source = sourceOf(answers)
    val handed = Option(kept.get(key)).filter(k => k.listings == listings && k.read.forall(_.stands(source)))
    handed match {
      case Some(k) =>
        k.usedAt.set(applies.get)
        handBacks.increment()
        k.read.foreach(_.note(answers, asked, reads))
        k.verdict
      case None =>
        val (verdict, held) = identifications(answers.family).resolved(listings, source)
        val read            = readsOf(held)
        read.foreach(_.note(answers, asked, reads))
        kept.put(key, Kept(listings, read, verdict, new java.util.concurrent.atomic.AtomicLong(applies.get)))
        resolves.increment()
        verdict
    }
  }

  /** Every family's verdict over `listings`, `inOrder` the families' answers in their order ([[verdict]]). */
  def verdicts(listings: Seq[Listing], inOrder: Seq[(VoterFamily, FamilyAnswers)], asked: mutable.Set[Question],
               reads: mutable.Map[Dependency, Long]): Seq[Answer[FamilyVerdict]] =
    inOrder.map { case (_, family) => verdict(listings, family, asked, reads) }

  /** An apply ended: the verdicts none of the last [[KeptApplies]] applies used are dropped. */
  def applied(): Unit = {
    val now = applies.incrementAndGet()
    kept.values.removeIf(k => now - k.usedAt.get() > KeptApplies)
    ()
  }
}

private[agreement] object FamilyVerdicts {
  /** The families' verdicts over the `venues`' pages, each family's resolved under `normalizer` and its calibration. */
  def over(venues: IdentityLookups, normalizer: TitleNormalizer, calibrations: Map[VoterFamily, IdentityCalibration]): FamilyVerdicts =
    new FamilyVerdicts(FamilyResolveKeys.Source(_, venues), normalizer, calibrations)

  /** A family's answer to `question` read, as its digest: in the receipt `reads` — answered or not, so an answer filed
   *  where none was reads the verdict again as one that moved does — and among the questions `asked` when a gap (its
   *  digest [[Dependency.Unanswered]]), or read and stale (asked again). */
  private[agreement] def noted(answers: FamilyAnswers, question: String, digest: Long, asked: mutable.Set[Question],
                               reads: mutable.Map[Dependency, Long]): Unit =
    notedAs(answers.family, question, digest, digest == Dependency.Unanswered || !answers.fresh(question), asked, reads)

  /** [[noted]], of `family`'s answer to `question`: among the questions `asked` where `asking` (a gap, or read and stale). */
  private[agreement] def notedAs(family: VoterFamily, question: String, digest: Long, asking: Boolean, asked: mutable.Set[Question],
                                 reads: mutable.Map[Dependency, Long]): Unit = {
    reads(Dependency.Answer(Question.Family(family, question))) = digest
    if asking then asked += Question.Family(family, question)
  }

  /** How many applies a verdict no apply used is kept for. */
  val KeptApplies = 8

  private final case class Kept(listings: Seq[Listing], read: Array[Read], verdict: Answer[FamilyVerdict],
                                  usedAt: java.util.concurrent.atomic.AtomicLong)

  /** One thing a verdict's resolve read, by its key ([[FamilyResolveKeys.ResolveKey]]: a family's answer, a venue's page or its
   *  presence) and the digest of what it read ([[digestOf]]). It stands while its key reads alike now. */
  private final case class Read(key: FamilyResolveKeys.ResolveKey[?], digest: Long) {
    def stands(source: FamilyResolveKeys.Source): Boolean = digestOf(key.readFrom(source)) == digest
    /** Noted as reading it afresh notes it ([[FamilyVerdicts.noted]]): a venue page is in no receipt of a family's verdict. */
    def note(answers: FamilyAnswers, asked: mutable.Set[Question], reads: mutable.Map[Dependency, Long]): Unit =
      key match {
        case answer: FamilyKeys.AnswerKey[?] => noted(answers, answer.question, digest, asked, reads)
        case _                               => ()
      }
  }

  /** What a resolve read, as the answers it ended holding hold it ([[FamilyResolveKeys.resolved]]), each [[Read]]. */
  private def readsOf(held: Map[HeldAnswers.Key[?], Any]): Array[Read] =
    held.iterator.collect { case (key: FamilyResolveKeys.ResolveKey[?], read) => Read(key, digestOf(read)) }.toArray

  /** What was read, as a receipt digests it: an answer by [[Dependency.digest]], a page's
   *  presence by whether it is there. */
  private def digestOf(read: Any): Long = read.asMatchable match {
    case answer: Answer[?] => Dependency.digest(answer)
    case has: Boolean      => if has then 1L else 0L
    case other             => throw new IllegalArgumentException(s"no resolve read $other")
  }
}

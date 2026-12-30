package services.identity

import services.identity.measures.{Listing, Resolution}
import tools.SpecPool
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.agreement.FamilyFinalReads
import models.{ListingKey, TmdbId}

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*
import scala.util.{Random, Try}
import services.identity.vocabulary.{Answer, Dependency, Question}
import ratchets.testsupport.ThePoint.thePoint

/**
 * THE FAMILY INDEX IS COMPLETE ([[FamilyIndex]]), over real slices: the committed drift slices
 * (`test/resources/fixtures/drift-slices/`) and pinned identity slices (`identity-slices/`), each replayed from its own
 * answers alone.
 *
 *  1. An index stands against the corpus it was read off: every recorded read digests as recorded (the recorder and a
 *     re-read digest alike), and every family resolved alone took what the corpus resolve took (A3) -- resolved against
 *     the corpus's context, and replayed from its recorded reads ALONE ([[FamilyIndex.replayAlone]]: no corpus, no lookup
 *     beyond what it recorded; a read outside them fails).
 *  2. A family whose index STANDS against another corpus decides there as it decided: for corpora that differ by a
 *     population outside it — some of the slice's listings taken out (a removal) or brought in (an addition), one other
 *     family's, one listing, a quarter, a half — every family whose entry [[FamilyIndex.Entry.stale]] finds nothing
 *     moved for keeps its members together, alone, and every member's take. A failure names a read the index lacks.
 *
 * IN PARTS ([[SliceParts]], as the real-family specs are): `FamilyIndexCompletenessPart<k>Spec` checks the slices of part
 * k, cut by the slices' measured cost, and part 1 also the check of no single slice. As one class it was 538-1,127 s
 * (Main runs 52750669320 and 52815338279), the floor `test (heavy2)` never went below; RealFamilyPartsSpec proves the
 * parts register every case of the whole, each once.
 */
abstract class FamilyIndexCompletenessSpec(part: Int) extends AnyFlatSpec with Matchers {
  import FamilyIndexCompletenessSpec.*

  private val slices: Seq[Path] = SliceParts.of(part, Slices)

  private lazy val checked: Map[Path, Try[Outcome]] = {
    SpecPool.usingContext(math.max(1, Runtime.getRuntime.availableProcessors / 2)) { ec =>
      slices.zip(scripts.ParallelTasks.all(slices)(dir => Try(check(dir)))(using
        ec)).toMap
    }
  }

  if SliceParts.holdsWholeChecks(part) then "the slices" should "be there" in { Slices should not be empty }

  slices.foreach { dir =>
    "A family index" should s"stand against its own corpus, and a standing family decide as it decided, in ${Root.relativize(dir)}" in {
      val outcome = checked(dir).get
      info(s"${outcome.families} families, ${outcome.comparisons} family comparisons over ${Perturbations} corpora each way: " +
        s"${outcome.standing} standing, ${outcome.stale} stale; reads per family p50 ${outcome.readsMedian}")
      withClue("A3, listings whose take resolved alone differs from the corpus resolve's: ")(outcome.apart shouldBe empty)
      withClue("reads that do not digest as recorded against their own corpus: ")(outcome.selfStale shouldBe empty)
      withClue("families whose replay from their recorded reads alone differs from the corpus resolve: ")(outcome.alone shouldBe empty)
      withClue("families whose index stands but whose decision moved (a read the index lacks): ")(outcome.violations shouldBe empty)
      info(s"final take: ${outcome.finalComparisons} comparisons, ${outcome.finalStanding} standing; ${outcome.finalReads}")
      thePoint {
        withClue("final take, families settled alone taking otherwise than the corpus's stage: ")(outcome.finalApart shouldBe empty)
        withClue("final take, a family's stage reads digesting otherwise in the corpus's stage: ")(outcome.finalSelfStale shouldBe empty)
        withClue("final take, families whose reads stand but whose final take moved (a read the index lacks): ")(outcome.finalViolations shouldBe empty)
      }
    }
  }
}

class FamilyIndexCompletenessPart1Spec extends FamilyIndexCompletenessSpec(1)
class FamilyIndexCompletenessPart2Spec extends FamilyIndexCompletenessSpec(2)
class FamilyIndexCompletenessPart3Spec extends FamilyIndexCompletenessSpec(3)
class FamilyIndexCompletenessPart4Spec extends FamilyIndexCompletenessSpec(4)

object FamilyIndexCompletenessSpec {
  val Root: Path         = Path.of("test", "resources", "fixtures")
  val Perturbations: Int = 6
  /** How many of the stage's own lookups are withheld, each its own corpus. */
  val Withheld: Int      = 2

  private def dirs(path: Path): Seq[Path] =
    if !Files.isDirectory(path) then Nil else Files.list(path).iterator().asScala.filter(Files.isDirectory(_)).toSeq
  /** Every drift slice (`drift-slices/<cc>/<name>`) and every pinned identity slice (`identity-slices/<name>`). */
  lazy val Slices: Seq[Path] =
    (dirs(Root.resolve("drift-slices")).flatMap(dirs) ++ dirs(Root.resolve("identity-slices"))).sortBy(_.toString)

  final case class Outcome(families: Int, comparisons: Int, standing: Int, stale: Int, readsMedian: Int, apart: Seq[String],
                           selfStale: Seq[String], alone: Seq[String], violations: Seq[String], finalComparisons: Int = 0,
                           finalStanding: Int = 0, finalApart: Seq[String] = Nil, finalSelfStale: Seq[String] = Nil,
                           finalViolations: Seq[String] = Nil, finalReads: String = "")

  /** What a family took in a corpus: each member's take, and whether its members are one family there and alone. */
  private def decided(whole: Resolution, members: Set[ListingKey]): (Map[ListingKey, Option[String]], Boolean) = {
    val takes  = members.toSeq.map(key => key -> whole.decisionOf.get(key).flatMap(PopulationMonotonicity.takeOf)).toMap
    val ids    = members.flatMap(whole.familyOf.get)
    val joined = ids.sizeIs == 1 && whole.familyOf.count { case (_, id) => ids(id) } == members.size
    (takes, joined)
  }

  /** `underlying` with one read `withheld`: answered as not known yet, as a lookup no store has filed. */
  private final class Withholding(underlying: IdentityLookups, withheld: Dependency) extends InterceptedLookups(underlying) {
    protected def around[A](read: LookupRead[A], ask: => Answer[A]): Answer[A] = if read.dependency == withheld then Answer.Unknown else ask
  }

  /** One corpus: its listings and lookups, its family index, its whole final take, and each family's final take settled
   *  ALONE (in entry order). */
  private final case class Corpus(listings: Seq[Listing], lookups: IdentityLookups, built: FamilyIndex.Built,
                                  whole: FamilyFinalReads.Settled, alone: Seq[FamilyFinalReads.Settled])

  /** A slice replayed from its own answers, and the corpora its listings make under other populations, answers and clocks. */
  private final class SliceCorpora(dir: Path) {
    private val run    = new scripts.IdentityDrift.SliceRun(dir)
    private val inputs = ResolveInputs.Unpinned
    val reads: scripts.IdentitySlice.Reads = run.readsAt(new tools.MutableClock(run.slice.recordedAt))
    val recorded: IdentityLookups          = scripts.IdentityDrift.memo(reads)
    val all: Seq[Listing]                  = run.listings
    val normalizer: services.titles.TitleNormalizer = reads.normalizer

    def corpus(listings: Seq[Listing], lookups: IdentityLookups, kept: FamilyIndex.Kept = FamilyIndex.Kept.Digests,
               at: java.time.Instant = run.slice.recordedAt, readsAt: scripts.IdentitySlice.Reads = reads): Corpus = {
      val built = FamilyIndex.build(listings, lookups, readsAt.normalizer, inputs, kept = kept)
      def settled(members: Seq[Listing]) = FamilyFinalReads.settle(readsAt, members, built.whole, lookups, at)
      Corpus(listings, lookups, built, settled(listings), built.index.entries.map(e => settled(listings.filter(l => e.members.contains(l.key)))))
    }

    /** The slice's listings and answers read by a clock past the year's turn (what a `Year` receipt reads). */
    def yearOn(): Corpus = {
      val later      = run.slice.recordedAt.plus(java.time.Duration.ofDays(366))
      val laterReads = run.readsAt(new tools.MutableClock(later))
      corpus(all, scripts.IdentityDrift.memo(laterReads), at = later, readsAt = laterReads)
    }

    def nowOf(c: Corpus) = FamilyIndex.now(c.listings, c.lookups, normalizer, inputs, c.built)

    /** Each family replayed ALONE from its recorded reads -- no corpus, no lookups beyond them -- against what the corpus took: where it differs. */
    def replayedAlone(full: Corpus): Seq[String] =
      full.built.index.entries.zip(full.built.recorded).flatMap { case (entry, kept) =>
        Try(FamilyIndex.replayAlone(kept, normalizer, inputs)).fold(e => Seq(s"${entry.name}: $e"),
          takes => entry.takes.collect { case (key, take) if takes.get(key).flatten != take =>
            s"${key.venue} | ${key.rawTitle}: corpus ${take.getOrElse("pending")}, alone ${takes.get(key).flatten.getOrElse("pending")}" })
      }
  }

  private def line(key: ListingKey, a: Option[String], b: Option[String]) = s"${key.venue} | ${key.rawTitle}: ${a.getOrElse("pending")} -> ${b.getOrElse("pending")}"

  /** The corpora a population apart -- one other family, one listing, a quarter, a half -- the listings each takes out. */
  private def droppedSets(rng: Random, families: Seq[FamilyIndex.Entry], all: Seq[Listing]): Seq[Set[ListingKey]] =
    (0 until Perturbations).map {
      case 0 if families.sizeIs >= 2 => families(rng.nextInt(families.size)).members.keySet
      case 1 | 2                     => Set(all(rng.nextInt(all.size)).key)
      case k                         => rng.shuffle(all.map(_.key)).take(math.max(1, all.size / (if k <= 4 then 4 else 2))).toSet
    }.filter(s => s.nonEmpty && s.size < all.size).distinct

  /** The reads to withhold, one corpus each: the stage's own lookups first (a cast, a release, a namesake's record the
   *  model never read), then any (a record's own answer the model reads too, off the corpus's context: withheld, the
   *  model's entry moves first). Also the stage-only lookups, counted in the report. */
  private def withheldReads(rng: Random, full: Corpus): (Seq[Dependency], Int) = {
    val families     = full.built.index.entries
    val modelRecords = families.flatMap(_.context.keys).collect { case FamilyIndex.ContextRead.Record(film) => film }.toSet
    val stageOnly = full.alone.flatMap(_.lookups.keys).distinct.filterNot(d => families.exists(_.answers.contains(d))).filter {
      case Dependency.Lookup(_, Dependency.Aspect.Answer, Question.FilmRecord(film)) => !modelRecords(film)
      case _                                                                       => true
    }.sortBy(Dependency.encode)
    val anyRead = families.flatMap(_.answers.keys).distinct.sortBy(Dependency.encode)
    ((rng.shuffle(stageOnly).take(Withheld) ++ rng.shuffle(anyRead).take(1)).distinct, stageOnly.size)
  }

  /** What the corpora compared so far showed: families compared, standing and stale, and where a standing family decided otherwise. */
  private final class Comparisons(corpora: SliceCorpora) {
    var comparisons, standing, stale, finalComparisons, finalStanding = 0
    val violations, finalViolations = Seq.newBuilder[String]

    /** Each family of `from` whose members are all in `to`: stale there, or standing and deciding as it decided. */
    def compare(from: Corpus, to: Corpus, label: String): Unit = {
      val now = corpora.nowOf(to)
      val present = to.listings.map(_.key).toSet
      from.built.index.entries.zip(from.alone).filter(_._1.members.keySet.subsetOf(present)).foreach { case (entry, settled) =>
        comparisons += 1
        val why = entry.stale(now)
        if why.nonEmpty then stale += 1
        else {
          standing += 1
          val (takes, joined) = decided(to.built.whole, entry.members.keySet)
          if !joined then violations += s"[$label] ${entry.name}: its members no longer one family alone"
          entry.takes.foreach { case (key, take) => if takes(key) != take then violations += s"[$label] ${line(key, take, takes(key))}" }
          // the final take: its model stands, and every read its stage made digests as recorded
          finalComparisons += 1
          if FamilyFinalReads.moved(settled, to.whole).isEmpty then {
            finalStanding += 1
            settled.takes.foreach { case (key, take) =>
              val there = to.whole.takes.get(key).flatten
              if there != take then finalViolations += s"[$label] ${line(key, take, there)}"
            }
          }
        }
      }
    }

    /** `full` against each corpus a population, a year and a read apart, both ways. */
    def perturbed(full: Corpus, dropped: Seq[Set[ListingKey]], withheld: Seq[Dependency]): Unit = {
      dropped.foreach { gone =>
        val rest = corpora.corpus(corpora.all.filterNot(l => gone(l.key)), corpora.recorded)
        compare(full, rest, s"removing ${gone.size}")
        compare(rest, full, s"adding ${gone.size}")
      }
      val yearOn = corpora.yearOn()
      compare(full, yearOn, "a year on")
      compare(yearOn, full, "a year back")
      withheld.foreach { read =>
        val without = corpora.corpus(corpora.all, new Withholding(corpora.recorded, read))
        compare(full, without, s"withholding ${Dependency.encode(read)}")
        compare(without, full, s"filing ${Dependency.encode(read)}")
      }
    }
  }

  def check(dir: Path): Outcome = {
    val corpora  = new SliceCorpora(dir)
    val all      = corpora.all
    val full     = corpora.corpus(all, corpora.recorded, kept = FamilyIndex.Kept.Values)
    val alone    = corpora.replayedAlone(full)
    val selfStale = full.built.index.stale(corpora.nowOf(full)).map { case (entry, why) => s"${entry.name}: ${why.take(5).mkString(", ")}" }
    // the final take: each family settled alone takes what the whole corpus's stage took, and reads what it reads
    val finalApart = full.alone.flatMap(f => f.takes.collect { case (key, take) if full.whole.takes.get(key).flatten != take =>
      line(key, full.whole.takes.get(key).flatten, take) })
    val finalSelfStale = full.built.index.entries.zip(full.alone).flatMap { case (entry, f) =>
      Option(FamilyFinalReads.moved(f, full.whole)).filter(_.nonEmpty).map(why => s"${entry.name}: ${why.take(5).mkString(", ")}") }
    // corpora a population apart and corpora one read apart: a lookup some family's stage read withheld (seeded per slice)
    val rng      = new Random(scala.util.hashing.MurmurHash3.stringHash(dir.getFileName.toString))
    val families = full.built.index.entries
    val dropped  = droppedSets(rng, families, all)
    val (withheld, stageOnly) = withheldReads(rng, full)
    val compared = new Comparisons(corpora)
    compared.perturbed(full, dropped, withheld)
    val sizes = families.map(e => e.context.size + e.answers.size).sorted
    Outcome(families.size, compared.comparisons, compared.standing, compared.stale, sizes.lift(sizes.size / 2).getOrElse(0),
      full.built.apart.map(k => s"${k.venue} | ${k.rawTitle}"), selfStale, alone, compared.violations.result().distinct, compared.finalComparisons,
      compared.finalStanding, finalApart, finalSelfStale, compared.finalViolations.result().distinct,
      s"receipts ${full.alone.map(_.receipts.size).sum}, stage lookups ${full.alone.map(_.lookups.size).sum}, stage-only $stageOnly, " +
        s"withheld ${withheld.map(Dependency.encode).mkString(" ")}, final takes moved by the stage ${full.whole.takes.count { case (k, t) =>
          full.built.whole.decisionOf.get(k).flatMap(PopulationMonotonicity.takeOf) != t }}")
  }
}

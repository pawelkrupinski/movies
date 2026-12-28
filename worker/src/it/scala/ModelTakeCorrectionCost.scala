package integration

import models.{ImdbId, ListingKey, TmdbId}
import services.agreementasks.{CatalogueAnswerStore, PosterAnswerStore}, services.tmdb.{FamilyAnswerStore, InMemoryTmdbDocuments, TmdbKind}
import services.identity.*
import services.identity.measures.{Listing, Resolution, ResolverDecision}

import services.identity.agreement.{AgreementStage, AgreementVerdicts, InMemoryAgreementVerdicts}
import tools.{CommandLine, ConvergenceStorage, SpecClock, UnmatchedClusters}

import services.identity.vocabulary.Answer

/**
 * MEASUREMENT: what reading the model's takes against the evidence that can correct them (`agreement.Correction`) costs a
 * projection's agreement phase, over the whole recorded corpora — the stage applied to the model's resolution with its
 * takes read (as the worker runs it) and with them passed by (every model take handed over as a pin: the stage as it
 * was): CPU, bytes allocated and wall time of a cold apply (a fresh stage over the verdicts a running worker kept, as at
 * a restart), of a warm one (the same stage, one answer filed elsewhere) and of a first deploy's (no correction kept
 * yet: every take read, none decided to stand), medians of 5 after a warm-up, and the heap the stages keep after an apply (used heap
 * after a full GC). The answers are those a whole-corpus dump filed (`answers-<cc>.jsonl`, `IdentityResolveDump`).
 *
 *   KINOWO_IDENTITY_FULL=pl,uk,de,es,us KINOWO_IDENTITY_CORPUS_DIR=<dir> KINOWO_FIXTURE_ROOT=<dir> KINOWO_IDENTITY_LIVE_GAPS_TMDB_KEY=<key>
 *   MONGODB_URI=<throwaway> MONGODB_DB=<unique>
 *   sbt "worker/IntegrationTest/runMain integration.ModelTakeCorrectionCost --answers <dump dir>"
 */
object ModelTakeCorrectionCost {

  val commandLine: CommandLine = CommandLine("ModelTakeCorrectionCost", "Measures what reading the model's takes against their corrections costs.",
    CommandLine.Value("answers", "dir", "the whole-corpus dump's answers-<cc>.jsonl (required)"))

  /** One country's inputs: its loaded corpus, answer store, the resolution as it was and as a pin passes it, the id finds. */
  private final case class CountryInput(loaded: DecorationCorpora.Loaded, store: FamilyAnswerStore, resolution: Resolution,
                                        pinned: Resolution, tmdbOf: ImdbId => Answer[Option[TmdbId]], byKey: Map[ListingKey, Listing]) {
    def resolutionOf(correcting: Boolean): Resolution = if correcting then resolution else pinned
  }

  def main(args: Array[String]): Unit = {
    val answers  = commandLine.parseOrExit(args).requiredPath("answers")
    val configuration = settings.ProcessConfiguration.resolve()
    val harness       = new settings.HarnessConfiguration(configuration.env)
    val storages = new tools.Collected[ConvergenceStorage]
    try {
      val inputs = new DecorationCorpora(configuration, storages).loaded.map(countryInput(_, answers, harness))
      measure(inputs)
    } finally storages.foreach(s => scala.util.Try(s.close()))
  }

  private def countryInput(l: DecorationCorpora.Loaded, answers: java.nio.file.Path, harness: settings.HarnessConfiguration): CountryInput = {
    val code = l.c.country.code
    val docs = new InMemoryTmdbDocuments
    FamilyAnswerFile.fileInto(docs, answers.resolve(s"answers-$code.jsonl"))
    val store = new FamilyAnswerStore(docs, SpecClock.Pinned, feed = new services.tmdb.FiledAnswerFeed)
    val resolution = IdentityResolver.resolve(l.listings, l.lookups, l.c.normalizer, ResolveInputs.Unpinned)
    // the stage as it was: every model take passed by, as a pin is
    val pinned = resolution.copy(decisions = resolution.decisions.map(d =>
      if d.film.isDefined && (d.basis == ResolverDecision.Basis.OwnMatch || d.basis == ResolverDecision.Basis.PooledMatch) then
        d.copy(basis = ResolverDecision.Basis.Pinned)(d.trace) else d))
    val finds = new java.util.concurrent.ConcurrentHashMap[ImdbId, Option[TmdbId]]()
    val tmdb  = harness.identityLiveGaps.map(key => new clients.HttpTmdbClient(new tools.RealHttpFetch(), apiKey = Some(settings.TmdbApiKey(key.tmdbKey)),
      language = l.c.country.language, bodies = new _root_.tools.JsonBodies))
    val tmdbOf: ImdbId => Answer[Option[TmdbId]] = imdb => Answer.Known(finds.computeIfAbsent(imdb, id =>
      tmdb.flatMap(client => scala.util.Try(client.findByImdbId(id).map(_.id)).toOption.flatten)))
    println(s"[$code] ${resolution.decisions.count(_.film.isDefined)} takes, ${docs.size(TmdbKind.Family)} answers")
    CountryInput(l, store, resolution, pinned, tmdbOf, l.listings.map(x => x.key -> x).toMap)
  }

  private def stageOf(input: CountryInput, verdicts: AgreementVerdicts, perApply: Int = AgreementStage.CorrectionsPerApply) = {
    val l = input.loaded
    services.identity.agreement.AgreementStageComposition(services.identity.agreement.AgreementStageComposition.Sources(
      UnmatchedClusters.familiesOf(l.c.country).map(f => f -> input.store.answers(f)).toMap, venuePages = l.lookups, tmdb = l.lookups,
      tmdbOf = input.tmdbOf, stored = verdicts, clock = SpecClock.Pinned, normalizer = l.c.normalizer,
      identities = modules.wiring.AgreementWiring.identities(l.c.country.code),
      listedOn = modules.wiring.AgreementWiring.listedOn(l.c.country.code), changes = input.store,
      posters = new PosterAnswerStore(input.store, SpecClock.Pinned),
      catalogue = new CatalogueAnswerStore(input.store, SpecClock.Pinned, UnmatchedClusters.CataloguePages), attempted = _ => false, givenUp = _ => true,
      attemptsMarked = Some(() => 0L), keys = new services.identity.agreement.InMemoryAgreementKeys),
      overrides = Set(services.identity.agreement.AgreementStageComposition.Override.CorrectionsPerApply(perApply)))
  }

  private def applied(stage: AgreementStage, input: CountryInput, correcting: Boolean) =
    stage.apply(input.resolutionOf(correcting), input.byKey.get, input.store.version)

  /** Each country's verdicts as a running worker keeps them, every take read once: what a restart loads. */
  private def keptVerdicts(inputs: Seq[CountryInput]): Map[Boolean, Seq[InMemoryAgreementVerdicts]] =
    Seq(false, true).map { correcting =>
      correcting -> inputs.map { input =>
        val verdicts = new InMemoryAgreementVerdicts
        applied(stageOf(input, verdicts, Int.MaxValue), input, correcting)
        verdicts
      }
    }.toMap

  /** Fresh stages over the kept verdicts — a restart — one apply each at the store's version. */
  private def cold(inputs: Seq[CountryInput], kept: Seq[InMemoryAgreementVerdicts], correcting: Boolean): Seq[AgreementStage] =
    inputs.zip(kept).map { case (input, verdicts) => val stage = stageOf(input, verdicts); applied(stage, input, correcting); stage }

  /** The first apply of a worker that never kept a correction: every take read, none decided to stand meanwhile. */
  private def first(inputs: Seq[CountryInput]): Unit =
    inputs.foreach(input => applied(stageOf(input, new InMemoryAgreementVerdicts), input, correcting = true))

  /** CPU nanoseconds, bytes allocated and wall nanoseconds of `run`, after a full GC. */
  private def measured(run: => Unit): (Long, Long, Long) = {
    val os = java.lang.management.ManagementFactory.getOperatingSystemMXBean.asInstanceOf[com.sun.management.OperatingSystemMXBean]
    System.gc()
    var allocated = 0L
    val (c0, w0) = (os.getProcessCpuTime, tools.Stopwatch.start())
    tools.ThreadAllocation.measure(allocated = _)(run)   // the stages apply on this thread
    (os.getProcessCpuTime - c0, allocated, w0.elapsed.toNanos)
  }

  private def median(xs: Seq[Long]) = xs.sorted.apply(xs.size / 2)

  private def measure(inputs: Seq[CountryInput]): Unit = {
    val kept = keptVerdicts(inputs)
    (1 to 2).foreach(_ => { cold(inputs, kept(true), true); cold(inputs, kept(false), false); first(inputs) })   // warm up both, the finds asked
    val firsts = (1 to 5).map(_ => measured(first(inputs)))
    println(f"cost\tfirst deploy\tcpu ${median(firsts.map(_._1)) / 1e6}%.0f ms alloc ${median(firsts.map(_._2)) / 1e6}%.1f MB wall ${median(firsts.map(_._3)) / 1e6}%.0f ms")
    Seq(false, true).foreach(correcting => printCost(inputs, kept(correcting), correcting))
  }

  private def printCost(inputs: Seq[CountryInput], kept: Seq[InMemoryAgreementVerdicts], correcting: Boolean): Unit = {
    val colds = (1 to 5).map(_ => measured(cold(inputs, kept, correcting)))
    val stages = cold(inputs, kept, correcting)
    // a warm apply: the same decisions, one answer filed elsewhere since (under an agreement id no verdict reads)
    val warms = (1 to 5).map { n => measured(inputs.zip(stages).foreach { case (input, stage) =>
      input.store.noteFiled(FamilyAnswerStore.questionId(services.identity.vocabulary.VoterFamily.values.head, s"cost|$n")); applied(stage, input, correcting) }) }
    val (held, heldBytes) = tools.costs.HeapMeter.retained(cold(inputs, kept, correcting))
    java.lang.ref.Reference.reachabilityFence(stages)
    val taken = held.zip(inputs).map { case (stage, input) => applied(stage, input, correcting) }
    def of(basis: ResolverDecision.Basis) = taken.map(_.decisions.count(_.basis == basis)).sum
    println(f"cost\t${if correcting then "correcting" else "as it was"}\tcold cpu ${median(colds.map(_._1)) / 1e6}%.0f ms alloc ${median(colds.map(_._2)) / 1e6}%.1f MB" +
      f" wall ${median(colds.map(_._3)) / 1e6}%.0f ms\twarm cpu ${median(warms.map(_._1)) / 1e6}%.0f ms alloc ${median(warms.map(_._2)) / 1e6}%.1f MB" +
      f" wall ${median(warms.map(_._3)) / 1e6}%.0f ms\theld by the stages ${heldBytes / 1e6}%.2f MB" +
      s"\twithdrawn ${of(ResolverDecision.Basis.Withdrawn)} corrected ${of(ResolverDecision.Basis.Corrected)}")
  }
}

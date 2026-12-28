package integration

import services.identity.agreement.{FamilyAnswers, FamilyIdentification, FamilyResolveKeys, UnifiedEvidence}
import services.agreementasks.PosterAnswerStore, services.tmdb.{FamilyAnswerStore, InMemoryTmdbDocuments, TmdbKind}
import services.identity.*
import services.identity.measures.{Evidence, Listing, PosterEvidence, ResolverDecision}

import services.identity.vocabulary.VoterFamily
import models.{ImdbId, ListingKey, TmdbId}
import tools.{CommandLine, ConvergenceStorage, UnmatchedClusters}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.zip.GZIPOutputStream
import scala.jdk.CollectionConverters.*
import services.identity.vocabulary.Answer

/**
 * The UNIFIED evidence model's training rows (docs/design/identity-resolver.md §20): for every cluster of the recorded
 * full corpora, every film its evidence reaches ([[UnifiedEvidence.contenders]]) with every signal of the model and the
 * agreement stage as a feature, labelled — re-runnable as the corpora, the labels and the answers move:
 *
 *   KINOWO_IDENTITY_FULL=pl,uk,de,es,us KINOWO_IDENTITY_CORPUS_DIR=<dir> KINOWO_FIXTURE_ROOT=<dir>
 *   [KINOWO_IDENTITY_FAMILY_SEED=<dir>] [KINOWO_IDENTITY_POSTER_CACHE=<dir>] [KINOWO_IDENTITY_LIVE_GAPS_TMDB_KEY=<key>]
 *   MONGODB_URI=<throwaway> MONGODB_DB=<unique>
 *   sbt "worker/IntegrationTest/runMain integration.IdentityUnifiedDataset --out <dir> [--threads 6]"
 *
 * The clusters the model leaves unmatched are the unmatched-cluster fixture's (`UnmatchedClusters`: their decisions,
 * the families' answers and the posters' hashes as captured, the agreement stage's takes on them by `replay`); the
 * rest are the whole corpus's resolve. Every family's verdict is the resolver over its answers as the stage asks it —
 * the fixture's, beside prod's filed answers (`KINOWO_IDENTITY_FAMILY_SEED`, with the model takes' answers and IMDb finds `ModelTakeAnswersFill` adds) — and the posters are hashed from
 * `KINOWO_IDENTITY_POSTER_CACHE` alone: nothing is asked of a family or a poster host here, a question no answer holds is
 * a missing signal. Labels, per contender:
 *
 *  - HAND (`identity-judgements.tsv`, the unmatched ratchet's labels, judged per listing as the ratchet judges a take): right, wrong,
 *    and every other contender of a cluster whose right film a label names is wrong;
 *  - WEAK: a cluster the model matched and no label judges — its film right, its other contenders wrong — unless a venue
 *    poster names another candidate against it, or a family took another film its title names: those are left out.
 *
 * Writes `<out>/training.tsv.gz` (one row per contender, the signals in [[UnifiedEvidence.Names]]'s order), the rows
 * `scripts.IdentityUnifiedFit` fits and measures, and `<out>/takes.tsv.gz`, those of them today's stack takes.
 */
object IdentityUnifiedDataset {

  val Header: Seq[String] = Seq("country", "cluster", "origin", "venue", "listings", "rawTitle", "film", "filmTitle", "today", "label", "source", "right",
    "wrong") ++ UnifiedEvidence.Names

  /** One contender's row: its cluster, where the cluster comes from (`fixture`: an unmatched cluster as the agreement
   *  stage took it; `corpus`: the model's decision), the venue its hold-out fold goes by, how many listings it holds, the
   *  film, whether today's stack takes it, its label (`1`, `0`, `""` unlabelled) and where that came from, how many of
   *  its listings a hand label judges it right and wrong for, and its signals. */
  final case class Row(country: String, cluster: String, origin: String, venue: String, listings: Int, rawTitle: String, film: String,
                       filmTitle: String, today: String, label: String, source: String, right: Int, wrong: Int, signals: Map[String, Double]) {
    def line: String = (Seq(country, cluster, origin, venue, listings.toString, clean(rawTitle), film, clean(filmTitle), today, label, source, right.toString,
      wrong.toString) ++ UnifiedEvidence.Names.map(name => signals.get(name).fold("0")(number))).mkString("\t")
  }
  private def clean(text: String) = text.replace('\t', ' ').replace('\n', ' ')
  private def number(x: Double) = if x == math.rint(x) then x.toLong.toString else String.format(java.util.Locale.ROOT, "%.2f", Double.box(x))

  val commandLine: CommandLine = CommandLine("IdentityUnifiedDataset", "Emits the unified evidence model's training rows over the recorded corpora.",
    CommandLine.Value("out", "dir", "where training.tsv.gz is written (required)"),
    CommandLine.Value("threads", "n", "resolving threads", default = Some("6")))

  def main(args: Array[String]): Unit = {
    val arguments = commandLine.parseOrExit(args)
    val out       = arguments.requiredPath("out")
    val threads   = arguments.requiredInt("threads")
    val configuration = settings.ProcessConfiguration.resolve()
    val harness       = new settings.HarnessConfiguration(configuration.env)
    val labels    = tools.IdentityJudgements.labels()
    val storages  = new tools.Collected[ConvergenceStorage]
    try {
      val rows    = new DecorationCorpora(configuration, storages).loaded.flatMap(l => country(l, harness, labels, threads))
      val written = write(out, rows)
      println(s"wrote $written: ${rows.size} rows")
    } finally storages.foreach(s => scala.util.Try(s.close()))
  }

  /** `<out>/training.tsv.gz`: the header, then the rows by country, cluster and film; and beside it `<out>/takes.tsv.gz`,
   *  the same of the rows today's stack takes alone — what `MatchedTakesLabelSpec` grades, re-emitted as the code moves
   *  while the training rows stay what the shipped unified weights and rules were fitted from. */
  def write(out: Path, rows: Seq[Row]): Path = {
    Files.createDirectories(out)
    val sorted = rows.sortBy(r => (r.country, r.cluster, r.film))
    writeRows(out.resolve("takes.tsv.gz"), sorted.filter(_.today == "1"))
    writeRows(out.resolve("training.tsv.gz"), sorted)
  }

  private def writeRows(written: Path, rows: Seq[Row]): Path = {
    val gz = new GZIPOutputStream(Files.newOutputStream(written))
    try gz.write((Header.mkString("\t") +: rows.map(_.line)).mkString("", "\n", "\n").getBytes(StandardCharsets.UTF_8))
    finally gz.close()
    written
  }

  /** A contender as the hand labels judge it: how many of its cluster's listings a label calls it right and wrong for. */
  final case class Judged(film: String, signals: Map[String, Double], right: Int, wrong: Int)

  /** Each contender's label (`1`, `0`, `""` unlabelled) and where it came from, and whether the cluster's weak label was
   *  withheld. HAND: right, wrong, a conflict left unlabelled, and every other contender of a cluster whose right film a
   *  label names is wrong. WEAK, for a model-taken (`taken`) corpus cluster no label denies: the taken film right, its
   *  other contenders wrong — unless a venue poster names another film against it, or a family dissents. */
  def labelsOf(judged: Seq[Judged], taken: String, fromFixture: Boolean): (Seq[(String, String)], Boolean) = {
    val handRight = judged.exists(k => k.right > 0 && k.wrong == 0)
    val weakOk = !fromFixture && taken.nonEmpty && judged.find(_.film == taken).exists(k =>
      k.wrong == 0 && !k.signals.contains("poster.otherMatches") && !k.signals.contains("family.dissent"))
    (judged.map { k =>
      if k.right > 0 && k.wrong == 0 then ("1", "hand")
      else if k.wrong > 0 && k.right == 0 then ("0", "hand")
      else if k.right > 0 then ("", "conflict")
      else if handRight then ("0", "hand")
      else if weakOk then (if k.film == taken then "1" else "0", "weak")
      else ("", "")
    }, !fromFixture && taken.nonEmpty && !weakOk)
  }

  /** What a country's clusters are read with: each family's answers, the poster store and cache, the finds, and the year the stage reads as this one. */
  private final case class Answered(answers: Seq[(VoterFamily, FamilyAnswers)], posterStore: PosterAnswerStore, posters: Option[CachedPosters],
                                    finds: Map[ImdbId, Option[TmdbId]], thisYear: Int)

  private type Cluster = ((Seq[Listing], ResolverDecision, ResolverDecision, IdentityLookups), Boolean)

  private def country(l: DecorationCorpora.Loaded, harness: settings.HarnessConfiguration, labels: Seq[UnmatchedClusters.Label],
                      threads: Int): Seq[Row] = {
    val c        = l.c
    val code     = c.country.code
    val started  = tools.Stopwatch.start()
    val capture  = Some(UnmatchedClusters.fixturePath(c.country)).filter(Files.exists(_)).map(UnmatchedClusters.read)
    val outcome  = capture.map(UnmatchedClusters.replay(_))
    val answered = answeredOf(l, harness, capture)
    val (clusters, fixtureSize) = clustersOf(l, capture, outcome)
    val rowsOf   = new ClusterRows(l, labels, answered)

    val pool = java.util.concurrent.Executors.newFixedThreadPool(threads)
    val rows = try clusters.map { case ((listings, model, today, venues), fromFixture) =>
      pool.submit(new java.util.concurrent.Callable[Seq[Row]] {
        def call(): Seq[Row] = scala.util.Try(rowsOf.of(code, listings, model, today, venues, fromFixture)).recover { case e =>
          rowsOf.count("failed"); System.err.println(s"[$code] ${model.members.headOption.map(ListingKey.serialised).getOrElse("")}: $e " +
            e.getStackTrace.take(6).mkString(" < ")); Nil
        }.get
      })
    }.flatMap(_.get()) finally pool.shutdown()

    val labelled = rows.groupBy(_.source).view.mapValues(_.size).toMap
    println(f"[${c.label}] ${clusters.size} clusters ($fixtureSize from the unmatched fixture) → ${rows.size} contender rows " +
      s"$labelled; ${rowsOf.stats.asScala.toSeq.sortBy(_._1).map { case (k, v) => s"$k ${v.get}" }.mkString(", ")} " +
      f"in ${started.seconds}%.0fs")
    rows
  }

  /** The families' answers (prod's filed ones, the fixture's beside them), the posters, and the IMDb ids a family took on TMDB:
   *  the capture's, and those `ModelTakeAnswersFill` found for the model's takes. */
  private def answeredOf(l: DecorationCorpora.Loaded, harness: settings.HarnessConfiguration, capture: Option[UnmatchedClusters.Capture]): Answered = {
    val c    = l.c
    val code = c.country.code
    val docs = new InMemoryTmdbDocuments
    harness.identityFamilySeed.foreach(seed => FamilyAnswerFile.fileInto(docs, seed.value.resolve(FamilyAnswerFile.exportName(code))))
    capture.foreach(cap => docs.put(TmdbKind.Family, cap.families.toSeq))
    val store   = new FamilyAnswerStore(docs, tools.SpecClock.Pinned, feed = new services.tmdb.FiledAnswerFeed)
    val answers: Seq[(VoterFamily, FamilyAnswers)] = UnmatchedClusters.familiesOf(c.country).map(f => f -> store.answers(f))
    val posterStore = new PosterAnswerStore(store, tools.SpecClock.Pinned)
    val posters = harness.identityPosterCache.map(cache => new CachedPosters(cache.value, live = None, c.country.language.getLanguage, offline = true))
    val seedFinds = harness.identityFamilySeed.map(_.value.resolve(s"finds-$code.tsv")).filter(Files.exists(_)).toSeq
      .flatMap(f => Files.readAllLines(f).asScala.filter(_.nonEmpty).map(_.split('\t')).map(a => ImdbId(a(0)) -> a.lift(1).flatMap(_.toIntOption).map(TmdbId(_))))
    val finds   = seedFinds.toMap ++ capture.fold(Map.empty[ImdbId, Option[TmdbId]])(_.finds)
    val thisYear = java.time.LocalDate.ofInstant(tools.SpecClock.Pinned.instant(), java.time.ZoneOffset.UTC).getYear
    Answered(answers, posterStore, posters, finds, thisYear)
  }

  /** The fixture's clusters, as the agreement stage took them, then the rest of the corpus as the model decided (each with whether
   *  it is the fixture's); and how many the fixture's are. */
  private def clustersOf(l: DecorationCorpora.Loaded, capture: Option[UnmatchedClusters.Capture], outcome: Option[UnmatchedClusters.Outcome]): (Seq[Cluster], Int) = {
    val fixture: Seq[(Seq[Listing], ResolverDecision, ResolverDecision, IdentityLookups)] = (for
      cap <- capture.toSeq
      out <- outcome.toSeq
      replay = new UnmatchedClusters.Replay(cap)
      held   = cap.listings.map(x => x.key -> x).toMap
      (model, agreed) <- out.model.decisions.zip(out.agreed.decisions)
    yield (model.members.flatMap(held.get), model, agreed, replay: IdentityLookups))
    val covered = fixture.flatMap(_._2.members).toSet
    val corpus  = DecorationCorpora.beyond(covered, l.unpinned.decisions)
      .map(decision => (decision.members.flatMap(l.byKey.get), decision, decision, l.lookups: IdentityLookups))
    (fixture.map(_ -> true) ++ corpus.map(_ -> false), fixture.size)
  }

  /** A country's contender rows, cluster by cluster, with a count of the clusters that read one way or another. */
  private final class ClusterRows(l: DecorationCorpora.Loaded, labels: Seq[UnmatchedClusters.Label], read: Answered) {
    import read.{answers, finds, posterStore, posters, thisYear}
    private val c = l.c
    val stats = new java.util.concurrent.ConcurrentHashMap[String, java.util.concurrent.atomic.AtomicInteger]()
    def count(what: String): Unit = stats.computeIfAbsent(what, _ => new java.util.concurrent.atomic.AtomicInteger()).incrementAndGet()

    def of(code: String, listings: Seq[Listing], model: ResolverDecision, today: ResolverDecision, venues: IdentityLookups,
           fromFixture: Boolean): Seq[Row] = {
      if listings.isEmpty then Nil else {
        val nodes    = model.members.flatMap(l.nodeOf.get).distinctBy(_.keys)
        if nodes.isEmpty then count("no-nodes")
        val verdicts = answers.flatMap { case (family, familyAnswers) =>
          new FamilyIdentification(c.normalizer, IdentityCalibration.resolver.withPriorSpread(family.priorSpread)).verdict(listings, FamilyResolveKeys.Source(familyAnswers, venues)).answered
        }
        if verdicts.nonEmpty then count("with-families")
        val distances = posterDistances(listings, nodes, verdicts)
        if distances.nonEmpty then count("with-posters")
        // the listings as their venues' pages state them, and as the model measures them — what the stage reads
        def page(x: Listing) = if venues.hasDetail(x) then venues.detail(x).answered.flatten else None
        val stated = listings.map(x => page(x).fold(x)(x.withPage))
        val contenders = UnifiedEvidence.contenders(UnifiedEvidence.ClusterEvidence(listings, model, nodes, verdicts, distances,
          imdb => finds.get(imdb).flatten, thisYear, stated, Some(x => Evidence.of(x, page(x)).measured)))
        val taken = today.film.map(id => s"tmdb:$id").orElse(today.fallback.filter(_.source == "imdb").map(f => s"imdb:${f.id}")).getOrElse("")
        val judged = contenders.map { k =>
          val verdict = scripts.IdentityConjunctionProbe.judged(k, code, listings, labels)
          Judged(k.film, k.signals, verdict.count(_ == TakeJudgements.Verdict.Confirmed), verdict.count(_ == TakeJudgements.Verdict.Denied))
        }
        val (labelling, weakExcluded) = labelsOf(judged, taken, fromFixture)
        if weakExcluded then count("weak-excluded")
        val rawTitle = listings.map(_.rawTitle).groupBy(identity).toSeq.sortBy(t => (-t._2.size, t._1)).head._1
        val cluster  = model.members.map(ListingKey.serialised).min
        val venue    = listings.map(_.venue).min
        val origin   = if fromFixture then "fixture" else "corpus"
        contenders.lazyZip(judged).lazyZip(labelling).map { case (k, j, (label, source)) =>
          Row(code, cluster, origin, venue, listings.size, rawTitle, k.film, k.title, if k.film == taken && taken.nonEmpty then "1" else "0", label, source,
            j.right, j.wrong, k.signals)
        }.toSeq ++ Option.when(taken.nonEmpty && !contenders.exists(_.film == taken)) {
          count("today-not-a-contender")
          Row(code, cluster, origin, venue, listings.size, rawTitle, taken, "", "1", "", "", 0, 0, Map.empty)
        }
      }
    }

    /** Each venue poster's nearest distance to each TMDB film the cluster's evidence reaches, as the agreement stage reads
     *  them — from the answers filed, else the poster cache; none where no poster is held. */
    private def posterDistances(listings: Seq[Listing], nodes: Seq[IdentityResolver.NodeEvidence], verdicts: Seq[services.identity.agreement.FamilyVerdict]):
        Seq[Map[TmdbId, Option[Int]]] = {
      val urls = PosterEvidence.urls(listings)
      if urls.isEmpty then Nil
      else {
        def answered[A](ask: => Answer[A], question: services.identity.vocabulary.PosterQuestion): Option[A] = ask.answered.orElse {
          posters.foreach(_.file(posterStore, Seq(question)))
          ask.answered
        }
        val shown = urls.flatMap(url => answered(posterStore.venue(url), services.identity.vocabulary.PosterQuestion.Venue(url)).flatten)
        if shown.isEmpty then Nil
        else scripts.PosterComparisons.distances(shown,
          scripts.PosterComparisons.filmsReached(nodes, verdicts, listings.filter(x => PosterEvidence.shows(x) && x.poster.isDefined))(finds.get(_).flatten))(
          film => answered(posterStore.film(film), services.identity.vocabulary.PosterQuestion.Film(film)).getOrElse(Nil))
      }
    }
  }
}

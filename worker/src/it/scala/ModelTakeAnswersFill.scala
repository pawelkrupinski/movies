package integration

import models.{ImdbId, TmdbId}
import services.agreementasks.{FamilyAnswerFiling, FamilySource, PosterAnswerStore}, services.tmdb.{FamilyAnswerStore, InMemoryTmdbDocuments, TmdbKind}
import services.identity.*
import services.identity.measures.{Listing, PosterEvidence, ResolverDecision}

import services.identity.agreement.{FamilyAnswers, FamilyIdentification, FamilyKeys, FamilyResolveKeys, FamilyVerdict, ForwardingFamilyAnswers}
import services.identity.vocabulary.VoterFamily
import tools.{CommandLine, ConvergenceStorage, UnmatchedClusters}

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*
import scala.util.Try
import services.identity.vocabulary.Answer

/**
 * Answers what the families and the posters would say of the clusters the MODEL matched — the evidence that can
 * contradict a model take, which production never asks for (the agreement stage questions unmatched clusters only), so
 * `integration.IdentityUnifiedDataset` can sign every model take's contenders with it:
 *
 *   KINOWO_IDENTITY_FULL=pl,uk,de,es,us KINOWO_IDENTITY_CORPUS_DIR=<dir> KINOWO_FIXTURE_ROOT=<dir>
 *   KINOWO_IDENTITY_FAMILY_SEED=<prod answers dir> KINOWO_IDENTITY_POSTER_CACHE=<dir> KINOWO_IDENTITY_AGREEMENT_CACHE=<dir>
 *   KINOWO_IDENTITY_LIVE_GAPS_TMDB_KEY=<key> MONGODB_URI=<throwaway> MONGODB_DB=<unique>
 *   sbt "worker/IntegrationTest/runMain integration.ModelTakeAnswersFill --out <seed dir> [--rounds 8] [--threads 6]"
 *
 * Every family's question is asked as the fill asks it (`ExperimentCacheFetch`: the experiment's cache, else live, four
 * at a time per host); every venue poster and every candidate's TMDB posters as `CachedPosters` keeps them. Writes
 * `<out>/<kinowo|kinowo_cc>.jsonl` (prod's answers with the new ones, the seed format) and `<out>/finds-<cc>.tsv` (the
 * IMDb ids a family took, found on TMDB) — `<out>` is then the dataset's `KINOWO_IDENTITY_FAMILY_SEED`. A re-run reads
 * what an earlier one filed and asks only what is still open.
 */
object ModelTakeAnswersFill {

  val commandLine: CommandLine = CommandLine("ModelTakeAnswersFill", "Asks the family and poster questions the model's takes leave open, into a seed.",
    CommandLine.Value("out", "dir", "the seed directory written (required)"),
    CommandLine.Value("rounds", "n", "the most rounds asked", default = Some("8")),
    CommandLine.Value("threads", "n", "asking threads", default = Some("6")),
    CommandLine.Value("posters", "true|false", "ask the posters", default = Some("true")),
    CommandLine.Value("families", "true|false", "ask the families", default = Some("true")),
    CommandLine.Value("only", "file", "the clusters asked, one least member key a line (default: all)"),
    CommandLine.Value("sample", "n", "ask a sample of this many clusters"))

  def main(args: Array[String]): Unit = {
    val arguments = commandLine.parseOrExit(args)
    val out     = arguments.requiredPath("out")
    val rounds  = arguments.requiredInt("rounds")
    val threads = arguments.requiredInt("threads")
    val askPosters  = arguments.get("posters").forall(_ != "false")
    val askFamilies = arguments.get("families").forall(_ != "false")
    // the clusters to ask families of (each by its least serialised member key, as the dataset names it), else all
    val only = arguments.path("only").map(f => Files.readAllLines(f).asScala.filter(_.nonEmpty).toSet)
    val sample = arguments.int("sample")
    val configuration = settings.ProcessConfiguration.resolve()
    val harness       = new settings.HarnessConfiguration(configuration.env)
    val cache    = harness.identityAgreementCache.getOrElse(sys.error("KINOWO_IDENTITY_AGREEMENT_CACHE")).value
    val storages = new tools.Collected[ConvergenceStorage]
    Files.createDirectories(out)
    try new DecorationCorpora(configuration, storages).loaded.foreach(l => country(l, harness, cache, out, rounds, threads, askPosters, askFamilies, only, sample))
    finally storages.foreach(s => Try(s.close()))
  }

  /** A family's answers that note every question still open, a venue's programme too — what a round asks. */
  private[integration] final class OpenNoting(inner: FamilyAnswers, open: java.util.Set[(VoterFamily, String)]) extends ForwardingFamilyAnswers(inner) {
    override protected def around[A](key: FamilyKeys.AnswerKey[A]): Answer[A] = {
      val answer = super.around(key)
      if answer == Answer.Unknown then open.add(family -> key.question)
      answer
    }
  }

  private def country(l: DecorationCorpora.Loaded, harness: settings.HarnessConfiguration, cache: Path, out: Path, rounds: Int,
                      threads: Int, askPosters: Boolean, askFamilies: Boolean, only: Option[Set[String]], sample: Option[Int]): Unit = {
    val c       = l.c
    val code    = c.country.code
    val started = tools.Stopwatch.start()
    val clusters = l.unpinned.decisions.filter(d => d.film.isDefined && d.basis != ResolverDecision.Basis.Pinned)
      .map(_.members.flatMap(l.byKey.get)).filter(_.nonEmpty)
    def name(listings: Seq[Listing]) = listings.map(x => models.ListingKey.serialised(x.key)).min
    // the clusters families are asked of: those named, and a fixed random sample of the rest
    val sampled = sample.fold(Set.empty[String])(n => new scala.util.Random(code.hashCode).shuffle(clusters.map(name)).take(n).toSet)
    val asking  = if !askFamilies then Nil else if only.isEmpty && sample.isEmpty then clusters
      else clusters.filter(ls => only.exists(_(code + "\t" + name(ls))) || sampled(name(ls)))
    Files.writeString(out.resolve(s"asked-$code.tsv"), asking.map(ls => s"$code\t${name(ls)}").sorted.mkString("", "\n", "\n"))

    val docs = new InMemoryTmdbDocuments
    harness.identityFamilySeed.foreach(seed => FamilyAnswerFile.fileInto(docs, seed.value.resolve(FamilyAnswerFile.exportName(code))))
    Some(UnmatchedClusters.fixturePath(c.country)).filter(Files.exists(_)).map(UnmatchedClusters.read).foreach(cap => docs.put(TmdbKind.Family, cap.families.toSeq))
    FamilyAnswerFile.fileInto(docs, out.resolve(FamilyAnswerFile.exportName(code)))
    val store    = new FamilyAnswerStore(docs, tools.SpecClock.Pinned, feed = new services.tmdb.FiledAnswerFeed)
    val families = UnmatchedClusters.familiesOf(c.country)
    val sources  = LiveFamilySources.of(new ExperimentCacheFetch(cache), c.country, families)
    val fill     = Fill(l, code, store, families, sources, asking, () => FamilyAnswerFile.write(docs, out.resolve(FamilyAnswerFile.exportName(code))))

    val rounded = askFamilyRounds(fill, rounds, threads)
    fill.save()
    println(s"[$code] families: ${asking.size} of ${clusters.size} model takes, ${rounded.asked} question(s) asked in ${rounded.rounds} round(s), ${rounded.stillOpen} still open")

    val finds = findsOf(fill, harness, out, rounded.verdicts)
    if askPosters then askPosterQuestions(fill, harness, clusters, rounded.verdicts, finds)
    println(f"[$code] done in ${started.seconds}%.0fs")
  }

  /** What a country's fill works with: its corpus, the family answers filed so far and where they are saved, the clusters families are asked of. */
  private final case class Fill(l: DecorationCorpora.Loaded, code: String, store: FamilyAnswerStore, families: Seq[VoterFamily],
                                sources: Map[VoterFamily, FamilySource], asking: Seq[Seq[Listing]], save: () => Unit)

  /** What the family rounds ended with: each asked cluster's verdicts, the questions filed, the rounds run and the questions still open. */
  private final case class FamilyRounds(verdicts: Seq[Seq[FamilyVerdict]], asked: Int, rounds: Int, stillOpen: Int)

  /** Every asked cluster's verdicts, the questions they left open filed from the sources, round after round until none is open or `rounds` ran. */
  private def askFamilyRounds(fill: Fill, rounds: Int, threads: Int): FamilyRounds = {
    val (l, code, store) = (fill.l, fill.code, fill.store)
    val pool = java.util.concurrent.Executors.newFixedThreadPool(threads)
    def verdictsOf(open: java.util.Set[(VoterFamily, String)]): Seq[Seq[FamilyVerdict]] = fill.asking.map { listings =>
      pool.submit(new java.util.concurrent.Callable[Seq[FamilyVerdict]] {
        def call(): Seq[FamilyVerdict] = fill.families.flatMap { family =>
          Try(new FamilyIdentification(l.c.normalizer, IdentityCalibration.resolver.withPriorSpread(family.priorSpread)).verdict(listings, FamilyResolveKeys.Source(new OpenNoting(store.answers(family), open), l.lookups)).answered).toOption.flatten
        }
      })
    }.map(_.get())

    var round    = 0
    var asked    = 0
    var open     = java.util.concurrent.ConcurrentHashMap.newKeySet[(VoterFamily, String)]()
    var verdicts = _root_.tools.AnyThrowable.rethrownAfter(verdictsOf(open))(_ => pool.shutdown())
    try {
      while !open.isEmpty && round < rounds do {
        round += 1
        val roundStart = tools.Stopwatch.start()
        val questions = open.asScala.toSeq
        println(s"[$code] round $round: ${questions.size} open question(s) ${questions.groupBy(_._1.label).view.mapValues(_.size).toMap}")
        tools.ConcurrentAsks.inLanes(questions.groupBy(_._1).values, atOnce = 4) { case (family, question) =>
          Try(FamilyAnswerFiling.file(store, family, fill.sources(family), question)); ()
        }
        asked += questions.size
        val seconds = roundStart.seconds
        println(f"[$code] round $round filed ${questions.size} in $seconds%.0fs (${questions.size / math.max(seconds, 0.001)}%.1f/s)")
        fill.save()
        open = java.util.concurrent.ConcurrentHashMap.newKeySet[(VoterFamily, String)]()
        verdicts = verdictsOf(open)
      }
    } finally pool.shutdown()
    FamilyRounds(verdicts, asked, round, open.size)
  }

  /** The IMDb ids a family took, on TMDB — what the dataset maps a pick by; kept in `finds-<cc>.tsv` beside what earlier runs found. */
  private def findsOf(fill: Fill, harness: settings.HarnessConfiguration, out: Path, verdicts: Seq[Seq[FamilyVerdict]]): java.util.concurrent.ConcurrentHashMap[String, String] = {
    val c = fill.l.c
    val tmdb = harness.identityLiveGaps.map(key => new clients.HttpTmdbClient(new tools.RealHttpFetch(), apiKey = Some(settings.TmdbApiKey(key.tmdbKey)),
      language = c.country.language, bodies = new _root_.tools.JsonBodies))
    val findsFile = out.resolve(s"finds-${fill.code}.tsv")
    val finds = new java.util.concurrent.ConcurrentHashMap[String, String]()
    if Files.exists(findsFile) then Files.readAllLines(findsFile).asScala.map(_.split('\t')).foreach(a => finds.put(a(0), a.lift(1).getOrElse("")))
    val imdbs = verdicts.flatten.flatMap(v => v.pick.map(_.record) ++ v.leaning).flatMap(_.crossIds.get("imdb")).distinct.filterNot(finds.containsKey)
    tools.ConcurrentAsks.each(imdbs, atOnce = 8)(imdb =>
      tmdb.flatMap(client => Try(client.findByImdbId(ImdbId(imdb)).map(_.id)).toOption).foreach(found => finds.put(imdb, found.fold("")(_.toString))))
    Files.writeString(findsFile, finds.asScala.toSeq.sorted.map { case (k, v) => s"$k\t$v" }.mkString("", "\n", "\n"))
    finds
  }

  /** Every venue poster and every film a poster is compared with, as the dataset compares them, asked and saved. */
  private def askPosterQuestions(fill: Fill, harness: settings.HarnessConfiguration, clusters: Seq[Seq[Listing]], verdicts: Seq[Seq[FamilyVerdict]],
                                 finds: java.util.concurrent.ConcurrentHashMap[String, String]): Unit = {
    val (l, code) = (fill.l, fill.code)
    val verdictOf = fill.asking.zip(verdicts).toMap
    val questions = clusters.map(ls => ls -> verdictOf.getOrElse(ls, Nil)).flatMap { case (listings, vs) =>
      val urls = PosterEvidence.urls(listings)
      if urls.isEmpty then Nil
      else {
        // a poster names another film against the take only where the evidence reaches two films or more
        val films = scripts.PosterComparisons.filmsReached(listings.flatMap(x => l.nodeOf.get(x.key)).distinctBy(_.keys), vs,
          listings.filter(x => PosterEvidence.shows(x) && x.poster.isDefined))(imdb => Option(finds.get(imdb.value)).flatMap(_.toIntOption).map(TmdbId(_)))
        if films.size < 2 then Nil
        else urls.map(services.identity.vocabulary.PosterQuestion.Venue(_)) ++ films.map(services.identity.vocabulary.PosterQuestion.Film(_))
      }
    }.distinct
    val posterStart = tools.Stopwatch.start()
    CachedPosters.of(harness, l.c.country).file(new PosterAnswerStore(fill.store, tools.SpecClock.Pinned), questions)
    val seconds = posterStart.seconds
    fill.save()
    println(f"[$code] posters: ${questions.size} question(s) in $seconds%.0fs (${questions.size / math.max(seconds, 0.001)}%.1f/s)")
  }
}

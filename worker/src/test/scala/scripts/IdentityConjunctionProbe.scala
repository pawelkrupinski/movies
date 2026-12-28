package scripts

import services.identity.agreement.{FamilyIdentification, FamilyResolveKeys, FamilyVerdict, SourceRecord, UnifiedEvidence, VenueListings}
import services.agreementasks.PosterAnswerStore, services.tmdb.{FamilyAnswerStore, InMemoryTmdbDocuments, TmdbKind}
import services.identity.*
import services.identity.measures.{Evidence, Film, Listing, PosterEvidence, ReleaseDating, ResolverDecision}

import models.{ListingKey, TmdbId}
import services.titles.TitleNormalizer
import tools.{CommandLine, UnmatchedClusters}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

/**
 * Every contender of every cluster the unmatched-cluster fixture's replay leaves untaken, with its signals and the facts a
 * weak signal reads (popularity, release, running time, poster distance, programme), judged by `identity-judgements.tsv` — the rows
 * a conjunction of weak signals is screened on offline before it is built.
 *
 *   sbt "worker/Test/runMain scripts.IdentityConjunctionProbe target/probe/contenders.tsv"
 *   sbt "worker/Test/runMain scripts.IdentityConjunctionProbe --alloc 5"    # the replay's allocation, over 5 runs
 */
object IdentityConjunctionProbe {
  /** The replay's allocation and time over every capture: `--alloc <runs>`. */
  private def allocation(runs: Int): Unit = {
    val captures = models.Country.all.filter(c => Files.exists(UnmatchedClusters.fixturePath(c))).map(c => UnmatchedClusters.read(UnmatchedClusters.fixturePath(c)))
    def once(): (Long, Long) = {
      val t = tools.Stopwatch.start()
      val (_, allocated) = tools.ThreadAllocation.of(captures.foreach(UnmatchedClusters.replay(_)))
      (allocated, t.elapsed.toNanos)
    }
    (1 to 3).foreach(_ => once())
    val measured = (1 to runs).map(_ => once())
    System.gc(); System.gc()
    val heap = java.lang.management.ManagementFactory.getMemoryMXBean.getHeapMemoryUsage.getUsed
    val mb = measured.map(_._1 / 1e6).sorted
    val ms = measured.map(_._2 / 1e6).sorted
    println(f"replay allocation MB: median ${mb(mb.size / 2)}%.1f min ${mb.head}%.1f max ${mb.last}%.1f; ms median ${ms(ms.size / 2)}%.0f; heap after GC ${heap / 1e6}%.1f MB")
  }

  val commandLine: CommandLine = CommandLine("IdentityConjunctionProbe", "Writes every untaken contender with its weak signals, judged.",
    CommandLine.Value("alloc", "runs", "measure the replay's allocation and time over this many runs instead"))
    .withPositionals(CommandLine.Positional("out", "where the contenders go (default: target/probe/contenders.tsv)"))

  def main(args: Array[String]): Unit = {
    val arguments = commandLine.parseOrExit(args)
    arguments.int("alloc") match {
      case Some(runs) => allocation(runs)
      case None       => contenders(outOf(arguments))
    }
  }

  /** Where the contenders go: the path named, else `target/probe/contenders.tsv`. */
  def outOf(arguments: CommandLine.Arguments): Path = Path.of(arguments.positional("out").getOrElse("target/probe/contenders.tsv"))

  /** What the labels say of each of `listings` taking `contender`. */
  def judged(contender: UnifiedEvidence.Contender, code: String, listings: Seq[Listing], labels: Seq[UnmatchedClusters.Label]): Seq[TakeJudgements.Verdict] =
    listings.map(x => UnmatchedClusters.verdict(UnmatchedClusters.Take(code, x.venue, x.rawTitle, contender.tmdb, contender.imdb.map(_.value), "", contender.title,
      contender.familyIds), labels))

  private val Header = Seq("country", "cluster", "venues", "listings", "rawTitle", "film", "title", "right", "wrong", "taken", "contenders",
    "popularity", "year", "runtime", "released", "releasedHere", "filmCountries", "posterBits", "modelP", "rank", "listingYear",
    "listingRuntime", "listingDirector", "weighedBy", "programme", "guards", "signals")

  private def contenders(out: Path): Unit = {
    val labels = tools.IdentityJudgements.labels()
    val today  = java.time.LocalDate.ofInstant(tools.SpecClock.Pinned.instant(), java.time.ZoneOffset.UTC)
    val rows = models.Country.all.filter(c => Files.exists(UnmatchedClusters.fixturePath(c))).flatMap(countryRows(_, labels, today))
    Files.createDirectories(out.toAbsolutePath.getParent)
    Files.writeString(out, (Header.mkString("\t") +: rows).mkString("", "\n", "\n"), StandardCharsets.UTF_8)
    println(s"wrote $out: ${rows.size} rows")
  }

  /** One country's capture, replayed once, and the answer stores every cluster's evidence is read from. */
  private final class CountryReplay(val country: models.Country) {
    val capture    = UnmatchedClusters.read(UnmatchedClusters.fixturePath(country))
    val outcome    = UnmatchedClusters.replay(capture)
    val replay     = new UnmatchedClusters.Replay(capture)
    val normalizer = TitleNormalizer.forCountry(country)
    private val docs = new InMemoryTmdbDocuments
    docs.put(TmdbKind.Family, capture.families.toSeq)
    private val store = new FamilyAnswerStore(docs, tools.SpecClock.Pinned, feed = new services.tmdb.FiledAnswerFeed)
    val answers     = UnmatchedClusters.familiesOf(country).map(f => f -> store.answers(f))
    val programmes  = modules.wiring.AgreementWiring.listedOn(country.code).map(store.answers)
    val posterStore = new PosterAnswerStore(store, tools.SpecClock.Pinned)
    val byKey       = capture.listings.map(l => l.key -> l).toMap
  }

  /** What one cluster's contenders are read against: its listings, the evidence of their nodes, the families' verdicts,
   *  the poster distances, the facts the venues state, and the film the venues' programme lists. */
  private final case class Cluster(code: String, model: ResolverDecision, listings: Seq[Listing], takenNow: String,
                                   candidates: Map[TmdbId, Seq[IdentityResolver.CandidateEvidence]], verdicts: Seq[FamilyVerdict],
                                   distances: Seq[Map[TmdbId, Option[Int]]], stated: Seq[Listing], listed: Option[SourceRecord],
                                   contenders: Seq[UnifiedEvidence.Contender]) {
    /** The most-billed raw title of the cluster, ties by text. */
    def rawTitle: String = listings.map(_.rawTitle).groupBy(identity).toSeq.sortBy(t => (-t._2.size, t._1)).head._1
  }

  private def countryRows(country: models.Country, labels: Seq[UnmatchedClusters.Label], today: java.time.LocalDate): Seq[String] = {
    val replayed = new CountryReplay(country)
    replayed.outcome.model.decisions.zip(replayed.outcome.agreed.decisions).flatMap { case (model, agreed) =>
      val listings = model.members.flatMap(replayed.byKey.get)
      if listings.isEmpty || agreed.basis == ResolverDecision.Basis.Event then Nil
      else {
        val cluster = clusterOf(replayed, model, agreed, listings, today)
        cluster.contenders.map(contenderRow(replayed.capture, cluster, _, labels))
      }
    }
  }

  private def clusterOf(r: CountryReplay, model: ResolverDecision, agreed: ResolverDecision, listings: Seq[Listing], today: java.time.LocalDate): Cluster = {
    val takenNow = agreed.film.map(id => s"tmdb:$id").orElse(agreed.fallback.map(f => s"${f.source}:${f.id}")).getOrElse("")
    val nodes    = IdentityResolver.evidenceOf(listings, r.replay, r.normalizer)(_ => true)
    val verdicts = r.answers.flatMap { case (family, fa) =>
      new FamilyIdentification(r.normalizer, IdentityCalibration.resolver.withPriorSpread(family.priorSpread)).verdict(listings, FamilyResolveKeys.Source(fa, r.replay)).answered }
    def page(x: Listing) = if r.replay.hasDetail(x) then r.replay.detail(x).answered.flatten else None
    val stated = listings.map { x =>
      page(x).fold(x) { detail =>
        val e = Evidence.of(x, Some(detail))
        x.copy(year = e.year, directors = e.directors, runtime = e.runtime, originalTitle = e.originalTitle, countries = e.countries)
      }
    }
    val distances = {
      val shown = PosterEvidence.urls(listings).flatMap(url => r.posterStore.venue(url).answered.flatten)
      if shown.isEmpty then Nil
      else PosterComparisons.distances(shown, PosterComparisons.filmsReached(nodes, verdicts, showing = Nil)(r.capture.finds.get(_).flatten))(
        film => r.posterStore.film(film).answered.getOrElse(Nil))
    }
    val contenders = UnifiedEvidence.contenders(UnifiedEvidence.ClusterEvidence(listings, model, nodes, verdicts, distances,
      imdb => r.capture.finds.get(imdb).flatten, today.getYear, stated, Some(x => Evidence.of(x, page(x)).measured)))
    val listed = r.programmes.flatMap(p => VenueListings.listed(listings, p.family, p.showing, p.record).answered.flatten)
    Cluster(r.country.code, model, listings, takenNow, nodes.flatMap(_.candidates).groupBy(_.tmdbId), verdicts, distances, stated, listed, contenders)
  }

  /** The film of a contender: the node's candidate, else the capture's film, else a record a family's verdict names. */
  private def filmOf(capture: UnmatchedClusters.Capture, c: Cluster, k: UnifiedEvidence.Contender): Option[Film] =
    k.tmdb.flatMap(c.candidates.get).map(_.head.film).orElse(k.tmdb.flatMap(id => capture.films.get(id).flatten))
      .orElse(c.verdicts.flatMap(v => v.pick.map(_.record) ++ v.leaning ++ v.weighed).find(r =>
        k.imdb.exists(r.imdb.contains) || k.tmdb.exists(r.tmdb.contains)).map(_.film))

  private def contenderRow(capture: UnmatchedClusters.Capture, c: Cluster, k: UnifiedEvidence.Contender, labels: Seq[UnmatchedClusters.Label]): String = {
    val verdict = judged(k, c.code, c.listings, labels)
    val film = filmOf(capture, c, k)
    val open = k.tmdb.flatMap(c.candidates.get).getOrElse(Nil).filterNot(_.denied)
    val weighedBy = c.verdicts.filter(v => v.weighed.exists(r => k.imdb.exists(r.imdb.contains) ||
      k.tmdb.exists(r.tmdb.contains))).map(_.family.label)
    val bits = k.tmdb.toSeq.flatMap(id => c.distances.flatMap(_.get(id).flatten)).minOption
    Seq(c.code, ListingKey.serialised(c.model.members.minBy(ListingKey.serialised)), c.listings.map(_.venue).distinct.size.toString,
      c.listings.size.toString, c.rawTitle, k.film, k.title,
      verdict.count(_ == TakeJudgements.Verdict.Confirmed).toString, verdict.count(_ == TakeJudgements.Verdict.Denied).toString,
      if c.takenNow.isEmpty then "" else if k.film == c.takenNow then "this" else "other", c.contenders.size.toString,
      film.flatMap(_.popularity).fold("")(p => f"$p%.2f"), film.flatMap(_.year).fold("")(_.toString),
      film.flatMap(_.runtime).fold("")(_.toString), film.flatMap(_.released).fold("")(_.toString),
      film.fold("")(_.releasedIn(c.code.toUpperCase(java.util.Locale.ROOT) match { case "UK" => "GB"; case cc => cc }) match {
        case ReleaseDating.Dated => "1"; case ReleaseDating.Undated => "0"; case ReleaseDating.Unknown => "" }),
      film.flatMap(_.countries).fold("")(_.mkString(",")), bits.fold("")(_.toString),
      open.map(_.probability).maxOption.fold("")(p => f"$p%.4f"), open.flatMap(_.rank).minOption.fold("")(_.toString),
      c.stated.flatMap(_.year).distinct.mkString(","), c.stated.flatMap(_.runtime).distinct.mkString(","),
      if c.stated.exists(_.directors.nonEmpty) then "1" else "0", weighedBy.mkString(","),
      c.listed.fold("")(r => if k.imdb.exists(r.imdb.contains) || k.tmdb.exists(r.tmdb.contains) ||
        k.familyIds.get("filmweb").exists(r.crossIds.get("filmweb").contains) then "this" else "other"),
      UnifiedEvidence.vetoes(n => k.signals.getOrElse(n, 0.0)).mkString(","),
      k.signals.toSeq.sortBy(_._1).map { case (n, x) => if x == 1.0 then n else f"$n=$x%.2f" }.mkString(";")
    ).map(_.replace('\t', ' ').replace('\n', ' ')).mkString("\t")
  }
}

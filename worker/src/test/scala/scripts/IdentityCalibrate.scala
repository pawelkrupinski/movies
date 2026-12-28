package scripts

import testsupport.SourceTrees
import models.{Country, TmdbId}
import play.api.libs.json.{JsArray, JsObject, Json}
import services.identity.{Backer, IdentityCalibration, VenueBacking}
import services.identity.measures.SourceReliability
import services.identity.measures.{BannerHouses, Film, IdentityMeasures, Measure}
import services.identity.vocabulary.TitleDecorations
import services.identity.agreement.Agreement
import services.identity.IdentityCalibration.{Bin, Calibration, CannotLinkRule, Condition, ScopeModel, SignalWeights, Threshold}
import scripts.IdentityCalibrationData.*
import tools.CommandLine

import java.io.{BufferedWriter, OutputStreamWriter}
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import java.util.zip.GZIPOutputStream
import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.util.hashing.MurmurHash3
import services.identity.measures.Measure.{Category, Missing, Number}

/**
 * Derives the identity resolver's weights, calibration, thresholds and cannot-link rules from
 * EVIDENCE, and writes them as data (`identity/src/main/resources/identity-weights.json`) beside the
 * labelled set they were fitted on (`test/resources/fixtures/identity/identity-labels.json.gz`).
 * Run through `scripts/identity-calibrate.sh`; docs/design/identity-resolver.md §14
 * reports what it measured.
 *
 * LABELS. Production's tmdbId for a listing is a PROPOSAL, not a label: some are wrong. It becomes
 * a positive only when the listing's own evidence, independent of every rule being calibrated,
 * corroborates it on at least `k` (default 2) of: the venue's year within ±1, a director TMDB
 * credits, the venue's original title naming it, and two or more other venues whose own year or
 * director back it — and nothing it published denies it. The IMDb cross-link is NOT a corroborator:
 * production's imdbId is TMDB's own external id for 99.9% of films (measured), so it is not
 * independent. Two or more denials (year off by 2+, a director nobody in the credits, an original
 * title sharing no word) mark the proposal CONTRADICTED: listed for healing, never used. The rest is
 * unlabelled and unused. Negatives are the other films the listing's own title search returned
 * (hard negatives: remakes, namesakes), for listings whose positive is corroborated.
 *
 * NO CIRCULARITY. A signal's weight is measured on labels that do not use that signal (leave one
 * corroborator out): the year's table is fitted on films corroborated by director, original title
 * and venues only. That is exactly naive Bayes' own assumption (signals independent given the film),
 * so the tables are unbiased under the model they feed. A cannot-link rule's false-veto rate is
 * measured on labels that use none of the rule's signals.
 *
 * SPLITS. Listings are grouped into families (connected by title key or by production film) and a
 * family goes wholly to one split by a hash of its smallest listing key: 50% train (weights, bins,
 * rules), 20% calibration (isotonic map, thresholds), 30% held out (every reported number). The
 * resolver's benchmark must use only the held-out split.
 */
object IdentityCalibrate {

  /** Where a refit writes: the RESOLVER's artefact, never the rating gate's pinned one. */
  val ResolverArtefact: Path = SourceTrees("identity/src/main/resources").file(IdentityCalibration.ResolverResourcePath)

  final case class Config(inputs: RecordedCorpora, prod: Option[Path], weightsOut: Path,
                          labelsOut: Path, reportDir: Path, epsilon: Option[Double], countries: Seq[String], version: String,
                          cases: Option[Path] = None, decorationsOut: Path = IdentityDecorationsLearn.Artefact)

  val commandLine: CommandLine = CommandLine("IdentityCalibrate", "Derives the identity resolver's weights, calibration, thresholds and cannot-links from the recorded corpora.",
    RecordedCorpora.options ++ Seq(
      CommandLine.Value("prod", "dir", "the production snapshots prod-<db>.jsonl"),
      CommandLine.Value("weights", "json", "where the resolver artefact is written", default = Some(ResolverArtefact.toString)),
      CommandLine.Value("labels", "json.gz", "where the labelled set is written", default = Some("test/resources/fixtures/identity/identity-labels.json.gz")),
      CommandLine.Value("report", "dir", "where the report goes", default = Some("target/identity-calibration")),
      // "certified": a cannot-link must never have fired on a same-film unit; a number relaxes that to a bound on the
      // false-veto rate.
      CommandLine.Value("epsilon", "certified|rate", "a cannot-link's false-veto bound", default = Some("certified")),
      CommandLine.Value("countries", "cc,…", "the countries relearned (default: every country)"),
      CommandLine.Value("version", "v", "the version the artefact is filed under", default = Some("unversioned")),
      // A JSONL of {"listingKey", "tmdbId", "name"}: evaluation only, never an input to a weight.
      CommandLine.Value("cases", "jsonl", "cases whose two models' probabilities the report lists side by side"),
      CommandLine.Value("decorations", "json", "where the title decorations are written", default = Some(IdentityDecorationsLearn.Artefact.toString)),
      CommandLine.Value("refit-signal", "signal", "refit that one listing-film table, and the cannot-links reading it, in place"),
      CommandLine.Flag("monotone-only", "refit the artefact's directed numeric signals from their own counts, in place: no corpus")
    )*).withPositionals(CommandLine.Positional("artefact", "with --monotone-only: the artefact refitted (default: the resolver's)"))

  def main(args: Array[String]): Unit = {
    val arguments = commandLine.parseOrExit(args)
    if arguments.flag("monotone-only") then refitMonotoneInPlace(arguments.positional("artefact").fold(ResolverArtefact)(Paths.get(_)))
    else {
      if arguments.positionals.nonEmpty then arguments.fail(s"${arguments.positionals.head}: an artefact is named only with --monotone-only")
      val cfg = Config(
        inputs         = RecordedCorpora.of(arguments),
        prod           = arguments.path("prod"),
        weightsOut     = arguments.requiredPath("weights"),
        labelsOut      = arguments.requiredPath("labels"),
        reportDir      = arguments.requiredPath("report"),
        epsilon        = arguments.get("epsilon").filter(_ != "certified").flatMap(_ => arguments.double("epsilon")),
        countries      = arguments.get("countries").map(_.split(",").toSeq).getOrElse(Country.all.map(_.code)),
        version        = arguments.required("version"),
        cases          = arguments.path("cases"),
        decorationsOut = arguments.requiredPath("decorations"))
      arguments.get("refit-signal").fold(run(cfg))(refitSignal(cfg, _))
    }
  }

  /** The artefact's directed numeric signals refitted by [[monotone]] from their own counts, in place — no corpus, no
   *  relearn ([[monotoneOnly]]). */
  private def refitMonotoneInPlace(file: Path): Unit = {
    val model = Json.parse(Files.readString(file)).as[IdentityCalibration]
    Files.writeString(file, Json.prettyPrint(Json.toJson(monotoneOnly(model))) + "\n")
    println(s"refitted monotone: $file")
  }

  // ── labels ────────────────────────────────────────────────────────────────────────────

  val Corroborators: Seq[String] = Seq("year", "director", "originalTitle", "venues")

  /** What a listing's own evidence says about the film production filed it under. */
  final case class Evidence(tmdbId: Int, agree: Set[String], deny: Set[String]) {
    def positive(excluded: Set[String], k: Int): Boolean = (agree -- excluded).size >= k && (deny -- excluded).isEmpty
    def contradicted: Boolean = deny.size >= 2
  }

  /** Which corroborator a signal would read, so its table is fitted on labels without it. */
  def corroboratorOf(signal: String): Option[String] = signal match {
    case "year.delta" | "year.distance" | "titleYear.delta" => Some("year")
    case "director"                      => Some("director")
    case "originalTitle"                 => Some("originalTitle")
    case "venues.corroborating"          => Some("venues")
    case "runtime.delta" | IdentityMeasures.RuntimeGap => Some("runtime")
    case _                               => None
  }

  private val NamedClosely = Set("exact", "original", "alternative", "segment")

  /** What a listing's own evidence says about production's proposal: `IdentityMeasures.ownAgreement`,
   *  plus a TITLE denial when the listing's title does not name the proposal closely but does name
   *  another film its own search returned (`others`) — "Vengadores: Endgame (Reestreno)" filed under
   *  Avengers: Doomsday agrees on year and directors, yet names Endgame. */
  def proposalAgreement(proposal: Map[String, Measure], others: Seq[Map[String, Measure]]): (Set[String], Set[String]) = {
    val (agree, deny) = IdentityMeasures.ownAgreement(proposal)
    val closely = (m: Map[String, Measure]) => m.get("title").exists { case Category(c) => NamedClosely(c); case _ => false }
    (agree, if !closely(proposal) && others.exists(closely) then deny + "title" else deny)
  }

  // ── one country's pairs ──────────────────────────────────────────────────────────────

  /** One listing-film pair: the listing, the candidate, its measurements. */
  final case class LfPair(obs: Int, tmdbId: Int, measures: Map[String, Measure])
  /** One listing-listing pair. */
  final case class LlPair(a: Int, b: Int, measures: Map[String, Measure])

  final case class CountryData(code: String, obs: IndexedSeq[Obs], evidence: Map[Int, Evidence], lf: Seq[LfPair],
                               ll: Seq[LlPair], prodFilms: Map[String, ProdFilm], details: Int => Option[Details],
                               stats: Map[String, Int])

  private def load(cfg: Config, country: Country, startIdx: Int, decorations: TitleDecorations): CountryData = {
    val cc = country.code
    val corpora = cfg.inputs.sources(country)
    val prod = cfg.prod.map(d => prodSnapshot(d.resolve(s"prod-${country.mongoDb}.jsonl"))).getOrElse(ProdSnapshot(Map.empty, Nil))
    val obs = listings(country, corpora, prod, startIdx, decorations).toIndexedSeq
    val answers = cfg.inputs.answers(country)
    println(s"[$cc] ${obs.size} listings (${obs.groupMapReduce(_.source)(_ => 1)(_ + _)}), ${prod.films.size} production films")
    val pools = candidatePools(obs, answers, prod)
    val lfPairs = listingFilmPairs(obs, pools)
    // Corroboration of production's proposal, from the listing's own evidence and other venues'.
    val proposal: Map[Int, Int] = obs.flatMap(o => o.prodFilm.flatMap(prod.films.get).flatMap(_.tmdbId).map(o.idx -> _)).toMap
    val evidence = proposalEvidence(obs, startIdx, lfPairs, proposal)
    val ll = listingListingPairs(obs, startIdx)
    val stats = Map(
      "listings" -> obs.size, "proposed" -> proposal.size, "proposalWithDetails" -> evidence.size,
      "lfPairs" -> lfPairs.size, "llPairs" -> ll.size)
    println(s"[$cc] $stats")
    CountryData(cc, obs, evidence, lfPairs, ll, prod.films, id => answers.details(TmdbId(id)), stats)
  }

  /** Each listing's candidate films by TMDB id, each with the best rank of the searches that returned it and the titles the venues publish for it. */
  private def candidatePools(obs: IndexedSeq[Obs], answers: TmdbAnswers, prod: ProdSnapshot): IndexedSeq[Map[Int, (Option[Int], Film)]] = {
    // Candidate pools: every film the listing's own title queries returned, best rank kept.
    val searched: IndexedSeq[Map[Int, (Option[Int], Film)]] = obs.map { o =>
      val ranked = answers.bestRanked(queries(o.listing))
      val fromSearch = ranked.map { case (id, (hit, rank)) =>
        id -> (Some(rank + 1), answers.details(TmdbId(id)).map(_.film).getOrElse(
          Film(hit.title, hit.originalTitle, Nil, hit.year, None, None, None, Some(hit.popularity))))
      }
      // Films the recorded answers know under one of the listing's title shapes, found by no
      // recorded search: remakes and namesakes the family's other lookups surfaced.
      val known = queries(o.listing).map(IdentityMeasures.key).flatMap(answers.byTitleKey.getOrElse(_, Nil)).distinct
        .filterNot(fromSearch.contains).flatMap(id => answers.details(TmdbId(id)).map(d => id -> (Option.empty[Int], d.film))).toMap
      val proposed = o.prodFilm.flatMap(prod.films.get).flatMap(_.tmdbId).flatMap(id => answers.details(TmdbId(id)).map(d => id -> d.film))
      val pool = fromSearch ++ known
      proposed.fold(pool)(p => if pool.contains(p._1) then pool else pool + (p._1 -> (None, p._2)))
    }
    // Each record with the titles the venues publish for it, as the resolver reads its candidates.
    val venueTitles = IdentityMeasures.venueTitles(obs.map(_.listing),
      searched.flatMap(_.toSeq.map { case (id, (_, f)) => TmdbId(id) -> f }).sortBy(_._1).distinctBy(_._1))
    val pools = searched.map(_.map { case (id, (rank, f)) => id -> (rank, IdentityMeasures.withVenueTitles(f, venueTitles.getOrElse(TmdbId(id), Nil))) })
    pools
  }

  /** Every listing's pairs with its candidate films, measured: the title relations, the venues corroborating, the houses the banners bill. */
  private def listingFilmPairs(obs: IndexedSeq[Obs], pools: IndexedSeq[Map[Int, (Option[Int], Film)]]): Seq[LfPair] = {
    // Venue co-occurrence: per title group, which venues' own facts back each candidate.
    val groups: Map[String, IndexedSeq[Int]] = obs.indices.groupBy(i => IdentityMeasures.key(obs(i).listing.title))
    // each member keyed by its venue and the page claim its facts are, as the resolver's corpus keys them (Backer)
    // (a feed's catalogue id, which claimOf reads first, is each venue's own listing for this count either way)
    def claimOf(o: Obs) = o.filmUrl.flatMap(SourceReliability.pageClaim).getOrElse(o.venue)
    val members = groups.view.mapValues(_.map(i => Backer(obs(i).venue, claimOf(obs(i))) -> obs(i).listing)).toMap

    val backing = new VenueBacking(members)
    // The houses the banners bill, learned from the pools as the resolver learns them from its candidates.
    val houses = BannerHouses.learn(obs.indices.flatMap(i =>
      BannerHouses.evidence(obs(i).listing, pools(i).toSeq.sortBy(_._1).map(_._2._2))))

    val lf = Seq.newBuilder[LfPair]
    obs.indices.foreach { i =>
      val o = obs(i); val pool = pools(i); val g = IdentityMeasures.titleGroups(o.listing)
      // The qualifier pieces, learned from the pool's records as the resolver learns them from its family's.
      val qualifiers = IdentityMeasures.Qualifiers.learn(pool.toSeq.sortBy(_._1).map(_._2._2))
      val closeTitles = pool.map { case (id, (_, f)) => id -> IdentityMeasures.titleRelation(o.listing, f, houses, qualifiers).value }
      val close = closeTitles.count { case (_, r) => IdentityMeasures.Rivalling(r) }
      pool.foreach { case (id, (rank, f)) =>
        val own = closeTitles(id)
        val rivals = close - (if IdentityMeasures.Rivalling(own) then 1 else 0)
        val venues = backing.corroborating(g, f, o.venue, claimOf(o))
        lf += LfPair(o.idx, id, IdentityMeasures.listingFilm(o.listing, f, rank, rivals, venues, houses, qualifiers))
      }
    }
    lf.result()
  }

  /** What production's proposals are corroborated and denied by, from the listing's own evidence and other venues'. */
  private def proposalEvidence(obs: IndexedSeq[Obs], startIdx: Int, lfPairs: Seq[LfPair], proposal: Map[Int, Int]): Map[Int, Evidence] = {
    val pairsOf = lfPairs.groupBy(_.obs)
    val own: Map[Int, (Set[String], Set[String])] =
      lfPairs.iterator.filter(p => proposal.get(p.obs).contains(p.tmdbId)).map { p =>
        p.obs -> proposalAgreement(p.measures, pairsOf(p.obs).filterNot(_.tmdbId == p.tmdbId).map(_.measures))
      }.toMap
    val byFilm = obs.filter(o => own.contains(o.idx)).groupBy(o => proposal(o.idx))
    val evidence: Map[Int, Evidence] = own.map { case (i, (agree, deny)) =>
      val o = obs(i - startIdx)
      // Other venues listing the SAME title that back the film by their own year or director, and
      // deny it on nothing. Same title only: a production film that already merged two remakes
      // ("Candyman (1992)" under the 2021 film) would otherwise vouch for its own mistake.
      val titleKey = IdentityMeasures.key(o.listing.title)
      val others = byFilm(proposal(i)).filter(x => x.venue != o.venue && IdentityMeasures.key(x.listing.title) == titleKey &&
          own(x.idx)._1.exists(c => c == "year" || c == "director") && own(x.idx)._2.isEmpty)
        .map(_.venue).distinct.size
      i -> Evidence(proposal(i), if others >= 2 then agree + "venues" else agree, deny)
    }
    evidence
  }

  /** The listing-listing pairs: listings sharing a block key (title, a banner segment, an original title). */
  private def listingListingPairs(obs: IndexedSeq[Obs], startIdx: Int): Seq[LlPair] = {
    // Listing-listing pairs: listings sharing a block key (title, a banner segment, an original
    // title); a large block is sampled deterministically (each member with its next 20 by hash).
    val blocks = mutable.HashMap.empty[String, mutable.ArrayBuffer[Int]]
    obs.foreach { o =>
      (o.listing.shapes ++ o.listing.originalTitle).map(IdentityMeasures.key).filter(_.nonEmpty).distinct
        .foreach(k => blocks.getOrElseUpdate(k, mutable.ArrayBuffer.empty) += o.idx)
    }
    val seenPairs = mutable.HashSet.empty[Long]
    val ll = Seq.newBuilder[LlPair]
    blocks.valuesIterator.foreach { members =>
      val ms = members.distinct.sortBy(i => MurmurHash3.stringHash(obs(i - startIdx).listingKey)).toIndexedSeq
      val n = ms.size
      // Every pair of a small block; in a large one each member with its next 20 by hash.
      val pairs: Iterator[(Int, Int)] =
        if n <= 41 then for x <- (0 until n).iterator; y <- (x + 1 until n).iterator yield (ms(x), ms(y))
        else for x <- (0 until n).iterator; d <- (1 to 20).iterator yield (ms(x), ms((x + d) % n))
      pairs.foreach { case (a, b) =>
        val (lo, hi) = if a < b then (a, b) else (b, a)
        if lo != hi && seenPairs.add(lo.toLong << 32 | hi.toLong) then {
          val oa = obs(lo - startIdx); val ob = obs(hi - startIdx)
          ll += LlPair(lo, hi, IdentityMeasures.listingListing(oa.listing, ob.listing, if oa.venue == ob.venue then IdentityMeasures.Venues.Same else IdentityMeasures.Venues.Different, sharedChainId(oa, ob)))
        }
      }
    }
    ll.result()
  }


  // ── statistics ───────────────────────────────────────────────────────────────────────

  /** Additive (Jeffreys) smoothing for every likelihood ratio. */
  private val Alpha = 0.5

  /** The Wilson bounds, shared with the resolver (`services.identity.vocabulary.RateBounds`). */
  export services.identity.vocabulary.RateBounds.{upperBound, upper95}

  /** The standard normal quantile, by bisection on the complementary error function
   *  (Abramowitz & Stegun 7.1.26, |error| < 1.5e-7). */
  def normalQuantile(p: Double): Double = {
    def cdf(x: Double): Double = {
      val t = 1 / (1 + 0.3275911 * math.abs(x) / math.sqrt(2))
      val erfc = t * (0.254829592 + t * (-0.284496736 + t * (1.421413741 + t * (-1.453152027 + t * 1.061405429)))) *
        math.exp(-x * x / 2)
      if x >= 0 then 1 - erfc / 2 else erfc / 2
    }
    var lo = -10.0; var hi = 10.0
    (0 until 100).foreach { _ => val mid = (lo + hi) / 2; if cdf(mid) < p then lo = mid else hi = mid }
    (lo + hi) / 2
  }

  /** G statistic of "these two cells have the same positive:negative ratio". */
  private def gStat(p1: Double, n1: Double, p2: Double, n2: Double): Double = {
    val tot = p1 + n1 + p2 + n2
    if tot == 0 then 0.0 else {
      val rowP = p1 + p2; val rowN = n1 + n2; val c1 = p1 + n1; val c2 = p2 + n2
      def term(o: Double, e: Double) = if o <= 0 || e <= 0 then 0.0 else o * math.log(o / e)
      2 * (term(p1, rowP * c1 / tot) + term(n1, rowN * c1 / tot) + term(p2, rowP * c2 / tot) + term(n2, rowN * c2 / tot))
    }
  }

  /** The 5% critical value of chi-square with one degree of freedom: two adjacent bins merge
   *  while their ratios are not significantly different — a statistical convention, not a
   *  domain constant. */
  private val MergeCritical = 3.841458820694124

  /** Adjacent integer values merged into bins until every neighbour pair differs significantly. */
  def mergeBins(counts: Seq[(Double, (Int, Int))]): Seq[(Double, Double, Int, Int)] = {
    val bins = mutable.ArrayBuffer.from(counts.sortBy(_._1).map { case (v, (p, n)) => (v, v, p, n) })
    var merging = bins.size > 1
    while merging do {
      val gs = (0 until bins.size - 1).map { i =>
        val a = bins(i); val b = bins(i + 1)
        // Scale by the class totals so the test compares likelihood RATIOS, not raw counts.
        i -> gStat(a._3.toDouble, a._4.toDouble, b._3.toDouble, b._4.toDouble)
      }
      val (i, g) = gs.minBy(_._2)
      if g < MergeCritical then {
        val a = bins(i); val b = bins(i + 1)
        bins(i) = (a._1, b._2, a._3 + b._3, a._4 + b._4); bins.remove(i + 1)
        merging = bins.size > 1
      } else merging = false
    }
    bins.toSeq
  }

  def llr(pos: Int, neg: Int, totPos: Int, totNeg: Int, cells: Int): Double =
    math.log((pos + Alpha) / (totPos + Alpha * cells)) - math.log((neg + Alpha) / (totNeg + Alpha * cells))

  /** Pool-adjacent-violators: a non-decreasing fit of labels by score, as (score, probability)
   *  knots at each block's mean score. */
  def isotonic(rows: Seq[(Double, Boolean)]): (Seq[Double], Seq[Double]) = {
    val sorted = rows.sortBy(_._1)
    val xs = mutable.ArrayBuffer.empty[Double]; val ys = mutable.ArrayBuffer.empty[Double]; val ws = mutable.ArrayBuffer.empty[Double]
    sorted.foreach { case (x, y) =>
      xs += x; ys += (if y then 1.0 else 0.0); ws += 1.0
      while ys.size > 1 && ys(ys.size - 2) >= ys.last do {
        val w = ws(ws.size - 2) + ws.last
        val y2 = (ys(ys.size - 2) * ws(ws.size - 2) + ys.last * ws.last) / w
        val x2 = (xs(xs.size - 2) * ws(ws.size - 2) + xs.last * ws.last) / w
        xs.remove(xs.size - 1); ys.remove(ys.size - 1); ws.remove(ws.size - 1)
        xs(xs.size - 1) = x2; ys(ys.size - 1) = y2; ws(ws.size - 1) = w
      }
    }
    // Keep probabilities off exact 0/1 by the same Jeffreys smoothing, per block.
    // Smoothing a small block can dip it under a larger one before it: re-impose the order.
    val smoothed = ys.indices.map(i => (ys(i) * ws(i) + Alpha) / (ws(i) + 2 * Alpha))
    (xs.toSeq, smoothed.scanLeft(0.0)(math.max).tail)
  }

  def auc(rows: Seq[(Double, Boolean)]): Double = {
    val sorted = rows.sortBy(_._1).toIndexedSeq
    var rankSum = 0.0; var i = 0
    while i < sorted.size do {
      var j = i; while j < sorted.size && sorted(j)._1 == sorted(i)._1 do j += 1
      val avg = (i + j + 1) / 2.0
      (i until j).foreach(k => if sorted(k)._2 then rankSum += avg)
      i = j
    }
    val np = sorted.count(_._2).toDouble; val nn = sorted.size - np
    if np == 0 || nn == 0 then Double.NaN else (rankSum - np * (np + 1) / 2) / (np * nn)
  }

  // ── fitting one scope ────────────────────────────────────────────────────────────────

  /** Missing values weighted 0: a side that is an artefact of the RECORDING, not of the evidence, or
   *  a comparison with nothing to compare that another measure already weighs. */
  val Neutral: Map[(String, String), String] = Map(
    ("director", "film")      -> "the candidate's credits were not fetched in the recorded trees (only candidates the pipeline examined have them), so missingness marks the sampling, not the film",
    ("runtime.delta", "film") -> "the candidate's details were not fetched in the recorded trees",
    ("country", "film")       -> "the candidate's details were not fetched in the recorded trees",
    ("search.rank", "not-returned") -> "negatives are drawn from the title search itself, so only a positive can be absent from it: the value marks the sampling",
    ("numeral", "none")       -> "neither title numbers itself: there is no instalment to compare, and the title relation already weighs the rest of the title",
    ("numeral", "unrelated")  -> "no reading of the listing names the film's series: the title relation already weighs a title naming another")

  /** One labelled pair. `unit` is what makes two pairs independent evidence: the family and the
   *  candidate. A wide release lists one film thousands of times with the same evidence, and those
   *  pairs are one observation, not thousands: counts, bin tests and false-veto bounds all count
   *  distinct units. */
  final case class Row(split: String, family: String, unit: String, country: String, measures: Map[String, Measure],
                       label: Set[String] => PairLabel)

  final case class Table(signal: String, weights: SignalWeights, positives: Int, negatives: Int)

  /** Each key's labelled positives and negatives, counted as (positives, negatives). */
  private def tallied[K](labelled: Seq[(K, Boolean)]): Map[K, (Int, Int)] =
    labelled.groupMapReduce(_._1)(p => if p._2 then (1, 0) else (0, 1))((a, b) => (a._1 + b._1, a._2 + b._2))

  def fitSignal(signal: String, rows: Seq[Row], labelFor: String => Set[String]): Table = {
    val lab = rows.flatMap(r => r.label(labelFor(signal)).observed(y => (r.unit, r.measures.get(signal), y))).distinct.map(t => t._2 -> t._3)
    val totP = lab.count(_._2); val totN = lab.size - totP
    val numeric = lab.exists(_._1.exists(_.isInstanceOf[Number]))
    val missing = tallied(lab.collect { case (Some(Missing(s)), y) => s -> y })
    val missingCounts = missing.map { case (s, (p, n)) => s"missing:$s" -> Seq(p, n) }
    val neutral       = missing.keys.flatMap(s => Neutral.get(signal -> s).map(s -> _)).toMap
    if numeric then {
      val values = tallied(lab.collect { case (Some(Number(x)), y) => x -> y }).toSeq
      val merged = mergeBins(values)
      val bins = IdentityMeasures.NumericDirection.get(signal).fold(merged)(monotone(merged, _, llr(_, _, totP, totN, merged.size + missing.size)))
      val cells = bins.size + missing.size
      // Contiguous: an unobserved value between two bins belongs to the nearer one.
      val cuts = bins.sliding(2).collect { case Seq(a, b) => (a._2 + b._1) / 2 }.toIndexedSeq
      val bs = bins.zipWithIndex.map { case ((_, _, p, n), i) =>
        Bin(if i == 0 then None else Some(cuts(i - 1)), if i == bins.size - 1 then None else Some(cuts(i)), llr(p, n, totP, totN, cells), p, n)
      }
      val miss = missing.map { case (s, (p, n)) => s -> (if Neutral.contains(signal -> s) then 0.0 else llr(p, n, totP, totN, cells)) }
      Table(signal, SignalWeights("numeric", bins = bs, missing = miss,
        counts = missingCounts, neutral = neutral), totP, totN)
    } else {
      val cats = tallied(lab.collect { case (Some(Category(v)), y) => v -> y })
      val cells = cats.size + missing.size
      val miss = missing.map { case (s, (p, n)) => s -> (if Neutral.contains(signal -> s) then 0.0 else llr(p, n, totP, totN, cells)) }
      val weighed = inOrder(cats, IdentityMeasures.EvidenceOrder.getOrElse(signal, Nil), llr(_, _, totP, totN, cells))
      Table(signal, SignalWeights("categorical",
        categories = weighed.map { case (v, (p, n)) => v -> llr(p, n, totP, totN, cells) },
        missing = miss,
        counts = cats.map { case (v, (p, n)) => v -> Seq(p, n) } ++ missingCounts, neutral = neutral), totP, totN)
    }
  }

  /** What [[monotoneOnly]] adds to the artefact's version, so its weights are told from the fit's. */
  val MonotoneSuffix = "-monotone"

  /** `model` with the listing-film scope's directed numeric signals ([[IdentityMeasures.NumericDirection]])
   *  refitted by [[monotone]] from the positives and negatives their bins and missing cells hold — what
   *  [[fitSignal]] fits them to since r5, applied to weights fitted before it without relearning
   *  (the full relearn moves the certified cut). A signal already monotone comes back as it was;
   *  every other signal and scope is untouched. */
  def monotoneOnly(model: IdentityCalibration): IdentityCalibration = {
    val scope = model.scopes.get(IdentityMeasures.ListingFilm)
    scope.fold(model) { listingFilm =>
      val refitted = listingFilm.signals.map { case (signal, weights) =>
        signal -> IdentityMeasures.NumericDirection.get(signal).filter(_ => weights.bins.nonEmpty).fold(weights) { direction =>
          val missingCounts = weights.missing.keys.toSeq.flatMap(side =>
            weights.counts.get(s"missing:$side").collect { case Seq(p, n) => side -> (p, n) })
          val totP = weights.bins.map(_.positives).sum + missingCounts.map(_._2._1).sum
          val totN = weights.bins.map(_.negatives).sum + missingCounts.map(_._2._2).sum
          val edges = weights.bins.map(bin => (bin.atLeast.getOrElse(Double.NegativeInfinity), bin.atMost.getOrElse(Double.PositiveInfinity),
            bin.positives, bin.negatives))
          val pooled = monotone(edges, direction, llr(_, _, totP, totN, edges.size + weights.missing.size))
          val cells  = pooled.size + weights.missing.size
          weights.copy(
            bins = pooled.map { case (lo, hi, p, n) =>
              IdentityCalibration.Bin(Option.when(!lo.isInfinite)(lo), Option.when(!hi.isInfinite)(hi), llr(p, n, totP, totN, cells), p, n) },
            missing = weights.missing.map { case (side, weight) =>
              side -> (if weights.neutral.contains(side) then 0.0
                       else missingCounts.collectFirst { case (`side`, (p, n)) => llr(p, n, totP, totN, cells) }.getOrElse(weight)) })
        }
      }
      model.copy(version = if model.version.endsWith(MonotoneSuffix) then model.version else model.version + MonotoneSuffix,
        scopes = model.scopes.updated(IdentityMeasures.ListingFilm, listingFilm.copy(signals = refitted)))
    }
  }

  /** Numeric bins fitted under their measure's direction ([[IdentityMeasures.NumericDirection]]) by
   *  pool-adjacent-violators, as [[inOrder]] fits categories: while a bin's ratio runs against the
   *  direction from its neighbour's, the two are one bin over both ranges from their summed counts. */
  def monotone(bins: Seq[(Double, Double, Int, Int)], direction: IdentityMeasures.EvidenceDirection,
               ratio: (Int, Int) => Double): Seq[(Double, Double, Int, Int)] = direction match {
    // Peaked: rising through the bins reaching 0, falling over those past it — each side pooled on its own counts.
    case IdentityMeasures.EvidenceDirection.Peaked =>
      val (upTo, past) = bins.sortBy(_._1).partition(_._1 <= 0)
      monotone(upTo, IdentityMeasures.EvidenceDirection.Rising, ratio) ++ monotone(past, IdentityMeasures.EvidenceDirection.Falling, ratio)
    case _ => pooled(bins, direction == IdentityMeasures.EvidenceDirection.Rising, ratio)
  }

  private def pooled(bins: Seq[(Double, Double, Int, Int)], rising: Boolean, ratio: (Int, Int) => Double): Seq[(Double, Double, Int, Int)] = {
    val pooled = mutable.ArrayBuffer.empty[(Double, Double, Int, Int)]
    def violated = pooled.size > 1 && {
      val a = pooled(pooled.size - 2); val b = pooled.last
      if rising then ratio(b._3, b._4) < ratio(a._3, a._4) else ratio(b._3, b._4) > ratio(a._3, a._4)
    }
    bins.sortBy(_._1).foreach { bin =>
      pooled += bin
      while violated do {
        val b = pooled.remove(pooled.size - 1); val a = pooled.remove(pooled.size - 1)
        pooled += ((a._1, b._2, a._3 + b._3, a._4 + b._4))
      }
    }
    pooled.toSeq
  }

  /** A categorical signal's counts fitted under its evidence order (strongest category first,
   *  `IdentityMeasures.EvidenceOrder`) by pool-adjacent-violators: while a weaker category's ratio
   *  beats a stronger one's, the two are weighed as one cell from their summed counts — the
   *  maximum-likelihood ratios under the order. Categories outside the order keep their own counts;
   *  the table still reports each category's own. */
  def inOrder(cats: Map[String, (Int, Int)], order: Seq[String], ratio: (Int, Int) => Double): Map[String, (Int, Int)] = {
    val blocks = mutable.ArrayBuffer.empty[(Seq[String], Int, Int)]
    def violated = blocks.size > 1 && {
      val (_, p1, n1) = blocks(blocks.size - 2); val (_, p2, n2) = blocks.last
      ratio(p2, n2) > ratio(p1, n1)
    }
    order.filter(cats.contains).foreach { c =>
      blocks += ((Seq(c), cats(c)._1, cats(c)._2))
      while violated do {
        val (cb, pb, nb) = blocks.remove(blocks.size - 1); val (ca, pa, na) = blocks.remove(blocks.size - 1)
        blocks += ((ca ++ cb, pa + pb, na + nb))
      }
    }
    cats ++ blocks.flatMap { case (cs, p, n) => cs.map(_ -> (p, n)) }
  }

  final case class Fitted(scope: String, tables: Seq[Table], prior: Double, calibration: Calibration) {
    def model: ScopeModel = ScopeModel(prior, tables.map(t => t.signal -> t.weights).toMap, calibration)
    def logOdds(m: Map[String, Measure]): Double = prior + tables.map(t => t.weights.weight(m.get(t.signal))).sum
    def probability(m: Map[String, Measure]): Double = calibration(logOdds(m))
  }

  /** One listing-film model measured on the held-out split, and at its own show cut. */
  final case class ModelScore(name: String, fitted: Fitted, auc: Double, logLoss: Double, cut: Double, wrong: Int, shown: Int,
                              recall: Double)

  /** A split's labelled pairs as independent units: each distinct (unit, score, label) once. */
  def units(rows: Seq[Row], split: String, score: Map[String, Measure] => Double): Seq[(Double, Boolean)] =
    rows.iterator.filter(_.split == split).flatMap(r => r.label(Set.empty).observed(y => (r.unit, score(r.measures), y)))
      .toSeq.distinct.map(u => u._2 -> u._3)

  def fit(scope: String, signals: Seq[String], rows: Seq[Row]): Fitted = {
    val train = rows.filter(_.split == "train")
    def excluded(signal: String): Set[String] = corroboratorOf(signal).toSet
    val tables = signals.map(s => fitSignal(s, train, excluded))
    val full = train.flatMap(_.label(Set.empty).observed(identity))
    val prior = math.log((full.count(identity) + Alpha) / (full.count(!_) + Alpha))
    val raw = Fitted(scope, tables, prior, Calibration("isotonic", Nil, Nil))
    val cal = units(rows, "calibration", raw.logOdds).map(u => u._1 -> u._2)
    val (xs, ps) = isotonic(cal)
    raw.copy(calibration = Calibration("isotonic", xs, ps))
  }

  // ── cannot-link rules ────────────────────────────────────────────────────────────────

  /** One atom of a rule: a category set, or a number at least a threshold — or, on a signed measure's
   *  negative side, at most one. */
  final case class Atom(signal: String, in: Seq[String] = Nil, atLeast: Option[Double] = None, atMost: Option[Double] = None) {
    def holds(m: Map[String, Measure]): Boolean = condition.holds(m)
    def condition: Condition = Condition(signal, in, atLeast, atMost)
    def render: String =
      if in.nonEmpty then s"$signal in {${in.mkString(",")}}"
      else atLeast.fold(f"$signal <= ${atMost.get}%.0f")(least => f"$signal >= $least%.0f")
  }

  /** A numeric rule atom's free threshold: `signal` at least `t`, or — `below` — at most `-t`, so
   *  a signed measure (the listing-film runtime, the venue's minutes less the record's) is vetoed on
   *  each side at its own distance from 0. Every threshold searched is positive either way. */
  final case class NumericSide(signal: String, below: Boolean) {
    def atom(t: Double): Atom = if below then Atom(signal, atMost = Some(-t)) else Atom(signal, atLeast = Some(t))
    def distance(x: Double): Double = if below then -x else x
  }

  final case class RuleStats(fp: Int, pos: Int, tn: Int, neg: Int, z: Double = 1.6448536269514722) {
    def falseVeto: Double = if pos == 0 then 0.0 else fp.toDouble / pos
    def upper: Double     = upperBound(fp, pos, z)
    /** Does the rule fire on different films significantly more than on same films? */
    def significant: Boolean = gStat(tn.toDouble, (neg - tn).toDouble, fp.toDouble, (pos - fp).toDouble) >= z * z &&
      tn.toDouble / math.max(1, neg) > fp.toDouble / math.max(1, pos)
    def trueVeto: Double  = if neg == 0 then 0.0 else tn.toDouble / neg
  }

  private val labelledCache = mutable.HashMap.empty[(Int, Set[String]), IndexedSeq[(String, Map[String, Measure], Boolean)]]

  /** The rows labelled without `excluded`'s corroborators, computed once per row set. */
  private def labelled(rows: Seq[Row], excluded: Set[String]): IndexedSeq[(String, Map[String, Measure], Boolean)] =
    labelledCache.getOrElseUpdate((System.identityHashCode(rows), excluded),
      rows.iterator.flatMap(r => r.label(excluded).observed(y => (r.unit, r.measures, y))).toIndexedSeq)

  /** A rule's rates over independent UNITS: a unit counts as vetoed when the rule fires on any of
   *  its pairs — conservative for the false-veto bound. */
  def unitStats(fires: Map[String, Measure] => Boolean, rows: IndexedSeq[(String, Map[String, Measure], Boolean)]): RuleStats = {
    val pos = mutable.HashSet.empty[String]; val neg = mutable.HashSet.empty[String]
    val fp = mutable.HashSet.empty[String]; val tn = mutable.HashSet.empty[String]
    rows.foreach { case (u, m, y) =>
      if y then { pos += u; if fires(m) then fp += u } else { neg += u; if fires(m) then tn += u }
    }
    RuleStats(fp.size, pos.size, tn.size, neg.size)
  }

  def ruleStats(atoms: Seq[Atom], rows: Seq[Row]): RuleStats =
    unitStats(m => atoms.forall(_.holds(m)), labelled(rows, atoms.flatMap(a => corroboratorOf(a.signal)).toSet))

  /** Search conjunctions of one or two atoms for the rules whose false-veto upper bound stays
   *  under `epsilon`, each at the threshold that vetoes the most different-film pairs. */
  def deriveRules(scope: String, rows: Seq[Row], categorical: Seq[Atom], numeric: Seq[String], epsilon: Option[Double]): Seq[(Seq[Atom], RuleStats)] = {
    def thresholds(side: NumericSide): Seq[Double] =
      rows.iterator.flatMap(r => number(IdentityMeasures.ruleMeasure(r.measures, side.signal))).map(side.distance)
        .filter(x => x > leastBound(side.signal) && x <= 120).toSeq.distinct.sorted
    // Each side a measure takes values on: an unsigned one only ever its upper side.
    val numAtoms: Map[NumericSide, Seq[Double]] =
      numeric.flatMap(s => Seq(NumericSide(s, below = false), NumericSide(s, below = true))).map(s => s -> thresholds(s)).filter(_._2.nonEmpty).toMap
    val sides = numeric.flatMap(s => Seq(NumericSide(s, below = false), NumericSide(s, below = true))).filter(numAtoms.contains)
    val shapes: Seq[(Seq[Atom], Option[NumericSide], Option[NumericSide])] =
      categorical.map(a => (Seq(a), None, None)) ++
        sides.map(s => (Nil, Some(s), None)) ++
        (for a <- categorical; b <- categorical if a.signal < b.signal yield (Seq(a, b), None, None)) ++
        (for a <- categorical; s <- sides if corroboratorOf(a.signal).isEmpty || corroboratorOf(a.signal) != corroboratorOf(s.signal) yield (Seq(a), Some(s), None)) ++
        (for s <- sides; t <- sides if s.signal < t.signal && corroboratorOf(s.signal) != corroboratorOf(t.signal) yield (Nil, Some(s), Some(t)))
    // Every shape is a hypothesis: bound each at a Bonferroni-corrected confidence, so the best of
    // many searched shapes does not pass on luck (the winner's curse).
    val z = normalQuantile(1 - 0.05 / shapes.size)
    println(f"[$scope] ${shapes.size} rule shapes, bound at z = $z%.3f")
    // Certified (default): the rule fired on no same-film unit. With an explicit epsilon: its
    // Bonferroni-corrected upper bound is under it.
    def passes(st: RuleStats): Boolean = epsilon.fold(st.fp == 0)(st.upper <= _)
    def best(fixed: Seq[Atom], free: Option[NumericSide]): Option[(Seq[Atom], RuleStats)] = free match {
      case None =>
        val st = ruleStats(fixed, rows).copy(z = z); Option.when(passes(st) && st.significant)(fixed -> st)
      case Some(sig) =>
        // The false-veto rate falls as the threshold rises: find the lowest passing threshold.
        val ts = numAtoms(sig).toIndexedSeq
        var lo = 0; var hi = ts.size - 1; var found: Option[(Seq[Atom], RuleStats)] = None
        while lo <= hi do {
          val mid = (lo + hi) / 2
          val atoms = fixed :+ sig.atom(ts(mid))
          val st = ruleStats(atoms, rows).copy(z = z)
          if passes(st) then { if st.significant then found = Some(atoms -> st); hi = mid - 1 } else lo = mid + 1
        }
        found
    }
    shapes.flatMap {
      case (fixed, None, _)          => best(fixed, None)
      case (fixed, Some(s), None)    => best(fixed, Some(s))
      case (fixed, Some(s), Some(t)) =>
        // Two free numbers: scan the first, binary-search the second.
        numAtoms(s).flatMap(v => best(fixed :+ s.atom(v), Some(t))).maxByOption(_._2.tn)
    }.map { case (atoms, st) => atoms.sortBy(_.signal) -> st }.distinctBy(_._1)
  }

  /** Keep rules greedily by how many different-film pairs they veto that no kept rule already
   *  does; a rule that adds none is redundant and dropped. */
  def selectRules(candidates: Seq[(Seq[Atom], RuleStats)], rows: Seq[Row]): Seq[(Seq[Atom], RuleStats)] = {
    val labelled = rows.flatMap(r => r.label(Set.empty).observed(r -> _)).toIndexedSeq
    val negIdx = labelled.indices.filter(i => !labelled(i)._2)
    val posIdx = labelled.indices.filter(i => labelled(i)._2)
    val posUnits = posIdx.map(i => labelled(i)._1.unit).toSet
    val vetoedNeg = mutable.BitSet.empty; val vetoedPos = mutable.HashSet.empty[String]
    val kept = mutable.ArrayBuffer.empty[(Seq[Atom], RuleStats)]
    var remaining = candidates.sortBy(c => (-c._2.tn, c._2.fp, c._1.map(_.render).mkString))
    var going = true
    while going && remaining.nonEmpty do {
      val scored = remaining.map { c =>
        val gain = negIdx.count(i => !vetoedNeg(i) && c._1.forall(_.holds(labelled(i)._1.measures)))
        c -> gain
      }.filter(_._2 > 0).sortBy { case (c, g) => (-g, c._2.fp, c._1.map(_.render).mkString) }
      scored.headOption match {
        case None => going = false
        case Some((c, _)) =>
          val newPos = posIdx.filter(i => c._1.forall(_.holds(labelled(i)._1.measures))).map(i => labelled(i)._1.unit).toSet -- vetoedPos
          if posUnits.nonEmpty then {
            kept += c
            negIdx.foreach(i => if c._1.forall(_.holds(labelled(i)._1.measures)) then vetoedNeg += i)
            newPos.foreach(vetoedPos += _)
          }
          remaining = remaining.filterNot(_._1 == c._1)
      }
    }
    kept.toSeq
  }

  /** The cannot-link rules `rows` certify ([[deriveRules]], [[selectRules]] on the fitting splits), those `reads` keeps
   *  only, each with its fitting and held-out stats. */
  def learnRules(scope: String, rows: Int => Seq[Row], categorical: Seq[Atom], numeric: Seq[String], epsilon: Option[Double],
                 reads: Seq[Atom] => Boolean = _ => true): Seq[(CannotLinkRule, Seq[Atom], RuleStats, RuleStats)] = {
    val fitRows = ruleRows(rows).filter(_.split != "test")
    val testRows = ruleRows(rows).filter(_.split == "test")
    selectRules(deriveRules(scope, fitRows, categorical, numeric, epsilon).filter(c => reads(c._1)), fitRows).map { case (atoms, st) =>
      val ts = ruleStats(atoms, testRows)
      (CannotLinkRule(atoms.map(_.render).mkString(" AND "), scope, atoms.map(_.condition), ts.falseVeto, ts.tn, st.upper, ts.trueVeto,
        ts.pos, ts.neg, "derived"), atoms, st, ts)
    }
  }

  // ── today's vetoes, re-expressed as signal predicates ───────────────────────────────

  private def cat(m: Map[String, Measure], s: String) = category(m.get(s))
  private def num(m: Map[String, Measure], s: String) = number(m.get(s))

  /** `MixedFilmDetector.deniesFilm` (the DeniedCandidate / VenueDeniesFilm veto). */
  def venueDeniesFilm(m: Map[String, Measure]): Boolean =
    num(m, "year.distance").exists(_ > 5) && cat(m, "director").contains("different")

  /** `MixedFilmDetector.wouldAddASecondFilm` (OriginalTitleNamesAnotherFilm). */
  def originalTitleNamesAnotherFilm(m: Map[String, Measure]): Boolean =
    cat(m, "originalTitle").contains("disjoint") && !cat(m, "director").contains("same_person") &&
      (IdentityMeasures.runtimeGap(m) match {
        case Some(d) => d > 2
        case None    => num(m, "year.distance").orElse(num(m, "year.delta").map(math.abs)).exists(_ > 1)
      })

  /** The containment fold's venue denial (the Faust refusal): a decorated-title match denied. */
  def faustFoldRefusal(m: Map[String, Measure]): Boolean =
    cat(m, "title").exists(Set("segment", "decorated")) && venueDeniesFilm(m)

  /** `MixedFilmDetector.describeDifferentFilms` between two listings (CinemasDescribeDifferentFilms). */
  def cinemasDescribeDifferentFilms(m: Map[String, Measure]): Boolean =
    cat(m, "originalTitle").contains("disjoint") && !cat(m, "director").contains("same_person") &&
      (num(m, "runtime.delta") match {
        case Some(d) => d > 2
        case None    => num(m, "year.delta").exists(_ > 1)
      })

  /** `ListingConstraints.venueCreditsApart`. */
  def venueCreditsApart(m: Map[String, Measure]): Boolean =
    cat(m, "venue").contains("same") && cat(m, "director").exists(Set("different", "shared_name", "incomparable"))

  val ExistingLf: Seq[(String, Map[String, Measure] => Boolean, Set[String])] = Seq(
    ("VenueDeniesFilm (DeniedCandidate)", venueDeniesFilm, Set("year", "director")),
    ("OriginalTitleNamesAnotherFilm", originalTitleNamesAnotherFilm, Set("year", "director", "originalTitle", "runtime")),
    ("Faust fold refusal (containment + venue denial)", faustFoldRefusal, Set("year", "director")))
  val ExistingLl: Seq[(String, Map[String, Measure] => Boolean, Set[String])] = Seq(
    ("CinemasDescribeDifferentFilms", cinemasDescribeDifferentFilms, Set("year", "director", "originalTitle", "runtime")),
    ("VenueCreditsApart", venueCreditsApart, Set("director")))

  // ── the run ──────────────────────────────────────────────────────────────────────────

  final case class Scope(name: String, signals: Seq[String], rows: Seq[Row])

  val LfSignals: Seq[String] = Seq("title", "numeral", "originalTitle", "year.delta", "titleYear.delta", "season.delta", "director",
    "runtime.delta", "country", "search.rank", "popularity.log2", "rivals", "venues.corroborating", "certificate")
  val LlSignals: Seq[String] = Seq("title", "originalTitle", "year.delta", "titleYear.delta", "season.delta", "director",
    "runtime.delta", "venue", "chainId")
  /** The atoms the cannot-link rules are searched over, per scope. */
  private val CatAtomsOfEveryScope: Seq[Atom] = Seq(Atom("director", Seq("different")), Atom("originalTitle", Seq("disjoint")),
    Atom("title", Seq("none")), Atom("title", Seq("none", "overlap")))
  val LfCatAtoms: Seq[Atom] = CatAtomsOfEveryScope :+ Atom("country", Seq("mismatch"))
  val LlCatAtoms: Seq[Atom] = CatAtomsOfEveryScope ++ Seq(Atom("venue", Seq("same")), Atom("chainId", Seq("different")))
  /** The listing-film rules read the runtime's SIZE ([[IdentityMeasures.RuntimeGap]]), not the signed `runtime.delta` its
   *  table weighs: a veto on one side alone was certified on whichever side the same-film units of a thin conjunction
   *  happened to fall ("director in {different} AND runtime.delta >= 6" beside the old ">= 54"). */
  val LfRuleNumbers: Seq[String] = Seq("year.distance", IdentityMeasures.RuntimeGap)
  /** The least distance a rule's bound on `signal` may sit above: a runtime within [[Agreement.RuntimeSlack]] minutes of
   *  the film's is a venue's rounding, trailers or a cut's minute, and the agreement counts it AS the film's — a
   *  cannot-link may not count it against. Without it a two-number rule certified on a thin context ("runtime.gap >= 1
   *  AND year.distance >= 2": no same-film unit dated two years off happened to run off at all) vetoed re-releases
   *  running one minute off their film (2046 at Kinoteka, "Entfesselte Begierde"). */
  def leastBound(signal: String): Double = if signal == IdentityMeasures.RuntimeGap then Agreement.RuntimeSlack.toDouble else 0.0
  /** The rule number a listing-film table's refit re-derives the rules of. */
  def ruleNumberOf(signal: String): String = if signal == "runtime.delta" then IdentityMeasures.RuntimeGap else signal
  val LlRuleNumbers: Seq[String] = Seq("year.delta", "runtime.delta")
  /** Measures a pair carries that no table weighs, and why. */
  val Unweighted: Map[String, String] = Map(
    "year.distance" -> "the unsigned twin of year.delta, which carries the weight; the cannot-link rules read the distance")

  private def splitOf(family: String): String = {
    val h = java.lang.Math.floorMod(MurmurHash3.stringHash(family), 10)
    if h < 5 then "train" else if h < 7 then "calibration" else "test"
  }

  /** The corpora's listings, their pairs and their labels, as every fit reads them. */
  final case class Prepared(data: Seq[CountryData], obsAll: Map[Int, Obs], familyOf: Map[Int, String], split: Map[Int, String],
                            evidence: Map[Int, Evidence], lfRows: Int => Seq[Row], llRows: Int => Seq[Row])

  /** Loads every country of `cfg` with the title shapes `decorations` reads, and labels its pairs. */
  def prepare(cfg: Config, decorations: TitleDecorations): Prepared = {
    val countries = Country.all.filter(c => cfg.countries.contains(c.code))
    var next = 0
    val data = countries.map { c => val d = load(cfg, c, next, decorations); next += d.obs.size; d }
    val obsAll: Map[Int, Obs] = data.flatMap(_.obs).map(o => o.idx -> o).toMap
    val evidence0: Map[Int, Evidence] = data.flatMap(_.evidence).toMap

    // Families: listings joined by title key or by production's film; split per family.
    val parent = mutable.HashMap.empty[String, String]
    def find(x: String): String = { val p = parent.getOrElse(x, x); if p == x then x else { val r = find(p); parent(x) = r; r } }
    def union(a: String, b: String): Unit = { val (ra, rb) = (find(a), find(b)); if ra != rb then { if ra < rb then parent(rb) = ra else parent(ra) = rb } }
    obsAll.values.foreach { o =>
      val me = s"l:${o.idx}"
      union(me, s"t:${o.country}:${IdentityMeasures.key(o.listing.title)}")
      o.prodFilm.foreach(f => union(me, s"f:${o.country}:$f"))
    }
    val familyRep = obsAll.values.groupBy(o => find(s"l:${o.idx}")).map { case (root, os) => root -> os.map(_.listingKey).min }
    val familyOf: Map[Int, String] = obsAll.values.map(o => o.idx -> familyRep(find(s"l:${o.idx}"))).toMap
    val split: Map[Int, String] = familyOf.view.mapValues(splitOf).toMap

    // The runtime DENIES a proposal where its own table (fitted on labels that never read the
    // runtime) says a different film is at least 19 times likelier than the same one — the 95%
    // convention as a likelihood ratio. Without it, two weak agreements (a year within one, other
    // venues listing the same spelling) label "Lalka (ale to horror)" (2025, 82 min) as the
    // 162-minute "Lalka" (2026) production merged it into.
    def lfRowsOf(ev: Map[Int, Evidence], k: Int): Seq[Row] = data.flatMap(_.lf).map { p =>
      val e = ev.get(p.obs)
      Row(split(p.obs), familyOf(p.obs), s"${familyOf(p.obs)}|${p.tmdbId}", obsAll(p.obs).country, p.measures,
        excluded => PairLabel.ofEvidence(e.filter(_.positive(excluded, k)))(_.tmdbId == p.tmdbId))
    }
    val runtimeDeny = fitSignal("runtime.delta", lfRowsOf(evidence0, 2).filter(_.split == "train"), _ => Set("runtime")).weights
    val RuntimeDenial = -math.log(19)
    val proposalRuntime: Map[Int, Option[Measure]] = data.flatMap(_.lf).iterator
      .filter(p => evidence0.get(p.obs).exists(_.tmdbId == p.tmdbId)).map(p => p.obs -> p.measures.get("runtime.delta")).toMap
    val evidence: Map[Int, Evidence] = evidence0.map { case (i, e) =>
      val m = proposalRuntime.getOrElse(i, None)
      i -> (if m.exists(_.isInstanceOf[Number]) && runtimeDeny.weight(m) <= RuntimeDenial then e.copy(deny = e.deny + "runtime") else e)
    }

    def lfRows(k: Int): Seq[Row] = lfRowsOf(evidence, k)
    def llRows(k: Int): Seq[Row] = data.flatMap(_.ll).map { p =>
      val (ea, eb) = (evidence.get(p.a), evidence.get(p.b))
      Row(split(p.a), familyOf(p.a), familyOf(p.a) + "|" + familyOf(p.b), obsAll(p.a).country, p.measures, excluded =>
        PairLabel.ofEvidence(for a <- ea if a.positive(excluded, k); b <- eb if b.positive(excluded, k) yield (a, b))(ab => ab._1.tmdbId == ab._2.tmdbId))
    }
    Prepared(data, obsAll, familyOf, split, evidence, lfRows, llRows)
  }

  /** `cfg.weightsOut` with ONE listing-film signal's table refitted from the corpora's labels exactly as [[run]] fits
   *  it (train split, labels without its own corroborator, under its [[IdentityMeasures.NumericDirection]]), and —
   *  when the cannot-link rules search it or its rule number ([[LfRuleNumbers]], [[ruleNumberOf]]) — the listing-film rules reading it re-derived and
   *  re-selected among themselves, replacing the ones that read it. Every other table, rule, the isotonic map and the
   *  thresholds stay as they are: the full relearn moves the certified cut, and a measure whose DEFINITION changed
   *  (the runtime turned signed) needs its own table refitted without moving anything else. The title shapes read the
   *  shipped decorations ([[TitleDecorations.resolver]]), as the resolver's do. */
  def refitSignal(cfg: Config, signal: String): Unit = {
    val model = Json.parse(Files.readString(cfg.weightsOut)).as[IdentityCalibration]
    val scope = IdentityMeasures.ListingFilm
    require(LfSignals.contains(signal), s"$signal is not a listing-film signal (${LfSignals.mkString(", ")})")
    val prepared = prepare(cfg, TitleDecorations.resolver)
    val table = fitSignal(signal, prepared.lfRows(2).filter(_.split == "train"), corroboratorOf(_).toSet)
    val ruleNumber = ruleNumberOf(signal)
    val rules = Option.when(LfRuleNumbers.contains(ruleNumber))(
      learnRules(scope, prepared.lfRows, LfCatAtoms, LfRuleNumbers, cfg.epsilon, reads = _.exists(_.signal == ruleNumber)))
    val listingFilm = model.scopes(scope)
    val refitted = model.copy(
      version = if model.version.endsWith(s"-$signal") then model.version else s"${model.version}-$signal",
      scopes = model.scopes.updated(scope, listingFilm.copy(signals = listingFilm.signals.updated(signal, table.weights))),
      cannotLinks = rules.fold(model.cannotLinks)(learned =>
        model.cannotLinks.filterNot(rule => rule.scope == scope && rule.all.exists(c => c.signal == signal || c.signal == ruleNumber)) ++
          learned.map(_._1)),
      provenance = model.provenance + (s"refit:$signal" ->
        s"scripts.IdentityCalibrate --refit-signal $signal over ${cfg.inputs.corpora.getFileName} and production ${cfg.prod.fold("not used")(_.getFileName.toString)}"))
    Files.writeString(cfg.weightsOut, Json.prettyPrint(Json.toJson(refitted)) + "\n")
    println(s"$signal (${table.positives} same / ${table.negatives} different units):")
    table.weights.bins.foreach(bin => println(f"  ${bin.atLeast.fold("-inf")(_.toString)}..${bin.atMost.fold("inf")(_.toString)}: ${bin.weight}%+.3f (${bin.positives} / ${bin.negatives})"))
    table.weights.missing.foreach { case (side, weight) => println(f"  missing:$side: $weight%+.3f") }
    rules.foreach(_.foreach { case (rule, _, st, ts) =>
      println(f"  cannot-link ${rule.name}: fit ${st.fp}/${st.pos} false, ${st.tn}/${st.neg} true; held out ${ts.fp}/${ts.pos} false, ${ts.tn}/${ts.neg} true") })
    println(s"refitted $signal: ${cfg.weightsOut}")
  }

  /** Rule labels: one corroborator left is enough (weaker labels can only OVERSTATE a rule's
   *  false vetoes, so the bound errs toward keeping a veto out). */
  def ruleRows(rows: Int => Seq[Row]): Seq[Row] = rows(1)

  def run(cfg: Config): Unit = {
    Files.createDirectories(cfg.reportDir)
    // The venue decorations first (`IdentityDecorationsLearn`): the title shapes every pair below is
    // measured on read them, as the resolver's do.
    val decorations = IdentityDecorationsLearn.learn(cfg.inputs, cfg.version)
    IdentityDecorationsLearn.write(decorations, cfg.decorationsOut)
    new Calibrating(cfg, prepare(cfg, decorations.decorationsOf)).run()
  }

  /** The cut of the listing-film shown ratings, and what the held-out split says of it: its wrong and shown counts, the shown units and the same-film ones. */
  private final case class ShowCut(cut: Double, wrong: Int, shown: Int, testShown: Seq[(Double, Boolean)], testSame: Int) {
    def heldOutRecall: Double = testShown.count(x => x._2 && x._1 >= cut).toDouble / math.max(1, testSame)
  }

  private def edge(bound: Option[Any]): String = bound.fold("")(_.toString)

  private def wrongAt(ds: Seq[(Double, Boolean)], t: Double) = { val acc = ds.filter(_._1 >= t); (acc.count(!_._2), acc.size) }

  /** One calibration run over `prepared`: fits every model, writes the report (markdown and JSON), the artefact and the labels,
   *  section by section in the order the report reads. */
  private final class Calibrating(cfg: Config, prepared: Prepared) {
    import prepared.{data, obsAll, familyOf, split, evidence, lfRows, llRows}

    private val lf2 = lfRows(2)
    private val ll2 = llRows(2)
    private val lfNb = fit(IdentityMeasures.ListingFilm, LfSignals, lf2)
    private val llFit = fit(IdentityMeasures.ListingListing, LlSignals, ll2)
    private val lfFit3 = fit(IdentityMeasures.ListingFilm, LfSignals, lfRows(3))
    private val llFit3 = fit(IdentityMeasures.ListingListing, LlSignals, llRows(3))

    private val report = new StringBuilder
    private def line(s: String = ""): Unit = { report.append(s).append('\n'); () }

    val contradicted = evidence.filter(_._2.contradicted)
    // Per independent unit (family and film): a wide release's thousand listings are one filing.
    val contradictedUnits = contradicted.keys.map(i => familyOf(i) -> evidence(i).tmdbId).toSet
    val corroboratedUnits = evidence.filter(_._2.positive(Set.empty, 2)).keys.map(i => familyOf(i) -> evidence(i).tmdbId).toSet
    val todayWrong = contradictedUnits.size.toDouble / (contradictedUnits.size + corroboratedUnits.size)
    // The evaluated units of the show cut: every labelled pair plus production's CONTRADICTED
    // filings, which are exactly the wrong ratings served today (see the show-ratings threshold).
    val contradictedPairs: Seq[Row] = data.flatMap(_.lf).filter(p => evidence.get(p.obs).exists(e => e.contradicted && e.tmdbId == p.tmdbId))
      .map(p => Row(split(p.obs), familyOf(p.obs), s"${familyOf(p.obs)}|${p.tmdbId}", obsAll(p.obs).country, p.measures, _ => PairLabel.Different))
    val shownRows = lf2 ++ contradictedPairs

    def run(): Unit = {
      labelCounts()
      val lfFit = chooseListingFilmModel()
      tables(lfFit, "Listing ↔ film signal tables")
      tables(llFit, "Listing ↔ listing signal tables")
      val lfQuality = quality("listing ↔ film", lfFit, lf2)
      val llQuality = quality("listing ↔ listing", llFit, ll2)
      val show = showRatings(lfFit)
      val ((lfCl, lfClM), (llCl, llClM)) = cannotLinkThresholds(lfFit)
      val (lfExisting, llExisting) = existingVetoes()
      val (lfRules, llRules) = derivedRules()
      sensitivities(lfFit)
      contradictedFilings()
      heldOutErrors(lfFit)
      writeArtefact(lfFit, show, (lfCl, lfClM), (llCl, llClM), lfRules ++ llRules)
      writeLabels()
      // The evidence classes are measured on the labels just written, against the artefact just written.
      IdentityEvidenceClasses.derive(cfg.inputs.fixtures, cfg.labelsOut, cfg.weightsOut, s"the --fixtures trees (${cfg.inputs.fixtures.getFileName})")

      val reportJs = Json.obj("listingFilm" -> lfQuality, "listingListing" -> llQuality,
        "existingVetoes" -> Json.obj("listingFilm" -> lfExisting, "listingListing" -> llExisting))
      Files.writeString(cfg.reportDir.resolve("calibration-report.json"), Json.prettyPrint(reportJs))
      Files.writeString(cfg.reportDir.resolve("calibration-report.md"), report.toString)
      println(report.toString)
      println(s"wrote ${cfg.weightsOut}, ${cfg.labelsOut}, ${cfg.reportDir}")
    }

    /** The label counts per country and overall, and today's measured wrong rate. */
    private def labelCounts(): Unit = {
      val totalListings = obsAll.size
      val proposed = data.map(_.stats("proposed")).sum
      val withDetails = evidence.size
      val corroborated2 = evidence.values.count(_.positive(Set.empty, 2))
      val corroborated3 = evidence.values.count(_.positive(Set.empty, 3))
      line("### Label counts")
      line()
      line("| country | listings | filed on a production tmdbId | with TMDB details | corroborated (k=2) | corroborated (k=3) | contradicted | unlabelled |")
      line("|---|---|---|---|---|---|---|---|")
      data.foreach { d =>
        val ev = d.evidence.values
        val c2 = ev.count(_.positive(Set.empty, 2)); val cx = ev.count(_.contradicted)
        line(s"| ${d.code} | ${d.obs.size} | ${d.stats("proposed")} | ${d.stats("proposalWithDetails")} | $c2 | ${ev.count(_.positive(Set.empty, 3))} | $cx | ${d.obs.size - c2 - cx} |")
      }
      line(s"| all | $totalListings | $proposed | $withDetails | $corroborated2 | $corroborated3 | ${contradicted.size} | ${totalListings - corroborated2 - contradicted.size} |")
      line()
      line(f"Today's measured wrong rate: ${contradictedUnits.size} contradicted of ${contradictedUnits.size + corroboratedUnits.size} decisive production filings, counted per family and film = ${100 * todayWrong}%.2f%% (per listing: ${contradicted.size} of ${contradicted.size + corroborated2}).")
      line()
    }

    /** Naive Bayes against the joint candidate on the held-out split; the kept listing-film fit. */
    private def chooseListingFilmModel(): Fitted = {
      val lfJoint = IdentityJointFit.fit(lfNb, lf2, LfSignals.filter(corroboratorOf(_).isEmpty).toSet, IdentityMeasures.EvidenceOrder)
      val candidates = Seq("naive Bayes" -> lfNb, "joint (logistic)" -> lfJoint).map { case (name, f) =>
        val cal = units(shownRows, "calibration", f.probability); val test = units(shownRows, "test", f.probability)
        val cut = cal.map(_._1).distinct.sorted.find { t => val (w, n) = wrongAt(cal, t); n > 0 && upper95(w, n) <= todayWrong }.getOrElse(1.0)
        val (w, n) = wrongAt(test, cut)
        val h = units(lf2, "test", f.logOdds).map { case (x, y) => (x, f.calibration(x), y) }
        val logLoss = -h.map { case (_, p, y) => math.log(math.max(1e-12, if y then p else 1 - p)) }.sum / h.size
        ModelScore(name, f, auc(h.map(x => x._1 -> x._3)), logLoss, cut, w, n, test.count(x => x._2 && x._1 >= cut).toDouble / math.max(1, test.count(_._2)))
      }
      val Seq(nbScore, jointScore) = candidates
      // Kept: the joint fit when it is the better probability model on the held-out split (lower
      // log-loss, no lower AUC) AND its show cut's held-out wrong share stays within today's rate.
      val jointWins = jointScore.logLoss < nbScore.logLoss && jointScore.auc >= nbScore.auc &&
        jointScore.shown > 0 && jointScore.wrong.toDouble / jointScore.shown <= todayWrong
      val lfFit = if jointWins then lfJoint else lfNb
      line("### Listing ↔ film model: naive Bayes against the joint candidate")
      line()
      line("| model | held-out AUC | held-out log-loss | show cut | held-out wrong of shown | recall at the cut |")
      line("|---|---|---|---|---|---|")
      candidates.foreach(c => line(f"| ${c.name} | ${c.auc}%.4f | ${c.logLoss}%.4f | ${c.cut}%.4f | ${c.wrong} of ${c.shown} | ${100 * c.recall}%.1f%% |"))
      line()
      line(s"Kept: **${if jointWins then "joint (logistic)" else "naive Bayes"}** (rule: lower held-out log-loss, no lower AUC, held-out wrong share at its cut within today's rate).")
      line()
      line("| free signal cell | naive Bayes | joint |")
      line("|---|---|---|")
      lfNb.tables.zip(lfJoint.tables).filter(t => corroboratorOf(t._1.signal).isEmpty).foreach { case (a, b) =>
        a.weights.categories.toSeq.sortBy(_._1).foreach { case (v, w) => line(f"| ${a.signal}=$v | $w%+.2f | ${b.weights.categories(v)}%+.2f |") }
        a.weights.bins.zip(b.weights.bins).foreach { case (x, y) => line(f"| ${a.signal} ${x.atLeast.fold("")(l => f"≥$l%.1f")} ${x.atMost.fold("")(h => f"≤$h%.1f")} | ${x.weight}%+.2f | ${y.weight}%+.2f |") }
        a.weights.missing.toSeq.sortBy(_._1).foreach { case (m, w) => line(f"| ${a.signal}=missing:$m | $w%+.2f | ${b.weights.missing(m)}%+.2f |") }
      }
      line()
      cfg.cases.foreach { path =>
        val byKey = obsAll.values.groupBy(_.listingKey)
        val pairs = data.flatMap(_.lf).groupBy(p => p.obs)
        line("| case | listing | film | naive Bayes p | joint p | shown under each |")
        line("|---|---|---|---|---|---|")
        Files.readAllLines(path).asScala.filter(_.trim.nonEmpty).map(Json.parse).foreach { js =>
          val (key, film, name) = ((js \ "listingKey").as[String], (js \ "tmdbId").as[Int], (js \ "name").asOpt[String].getOrElse(""))
          byKey.get(key).flatMap(_.headOption).flatMap(o => pairs.get(o.idx).flatMap(_.find(_.tmdbId == film)).map(o -> _)) match {
            case Some((o, p)) =>
              val (a, b) = (lfNb.probability(p.measures), lfJoint.probability(p.measures))
              line(f"| $name | ${o.listing.title} @ ${o.venue} | $film | $a%.3f | $b%.3f | ${if a >= nbScore.cut then "yes" else "no"} / ${if b >= jointScore.cut then "yes" else "no"} |")
            case None => line(s"| $name | $key | $film | — | — | not among the calibration's pairs |")
          }
        }
        line()
      }
      lfFit
    }

    private def tables(f: Fitted, title: String): Unit = {
        line(s"### $title")
        line()
        f.tables.foreach { t =>
          line(s"**${t.signal}** (fitted on ${t.positives} same / ${t.negatives} different pairs, labels without `${corroboratorOf(t.signal).getOrElse("-")}`)")
          line()
          line("| value | same | different | log-LR |")
          line("|---|---|---|---|")
          t.weights.bins.foreach { b =>
            val range = (b.atLeast, b.atMost) match {
              case (None, None)         => "any"
              case (None, Some(h))      => f"≤ $h%.0f"
              case (Some(l), None)      => f"≥ $l%.0f"
              case (Some(l), Some(h))   => if l == h then f"$l%.0f" else f"$l%.0f … $h%.0f"
            }
            line(f"| $range | ${b.positives} | ${b.negatives} | ${b.weight}%+.2f |")
          }
          t.weights.categories.toSeq.sortBy(-_._2).foreach { case (v, w) =>
            val c = t.weights.counts.getOrElse(v, Seq(0, 0)); line(f"| $v | ${c.head} | ${c(1)} | $w%+.2f |")
          }
          t.weights.missing.toSeq.sortBy(_._1).foreach { case (s, w) =>
            val c = t.weights.counts.getOrElse(s"missing:$s", Seq(0, 0))
            line(f"| missing:$s | ${c.head} | ${c(1)} | $w%+.2f${if t.weights.neutral.contains(s) then " (neutral)" else ""} |")
          }
          line()
        }
    }

    private def heldOut(f: Fitted, rows: Seq[Row]): Seq[(Double, Double, Boolean)] =
      units(rows, "test", f.logOdds).map { case (x, y) => (x, f.calibration(x), y) }

    private def quality(name: String, f: Fitted, rows: Seq[Row]): JsObject = {
        val h = heldOut(f, rows)
        val brier = h.map { case (_, p, y) => val t = if y then 1.0 else 0.0; (p - t) * (p - t) }.sum / h.size
        val logLoss = -h.map { case (_, p, y) => math.log(math.max(1e-12, if y then p else 1 - p)) }.sum / h.size
        val a = auc(h.map(x => x._1 -> x._3))
        val bins = (0 until 10).map { b =>
          val in = h.filter { case (_, p, _) => math.min(9, (p * 10).toInt) == b }
          (b, in.size, if in.isEmpty then Double.NaN else in.map(_._2).sum / in.size, if in.isEmpty then Double.NaN else in.count(_._3).toDouble / in.size)
        }
        line(s"### Calibration, $name (held-out split: ${h.size} units, ${h.count(_._3)} same)")
        line()
        line(f"AUC ${a}%.4f, Brier ${brier}%.4f, log-loss ${logLoss}%.4f.")
        line()
        line("| predicted bin | units | mean predicted | observed same |")
        line("|---|---|---|---|")
        bins.filter(_._2 > 0).foreach { case (b, n, mp, obsd) => line(f"| ${b / 10.0}%.1f–${(b + 1) / 10.0}%.1f | $n | $mp%.3f | $obsd%.3f |") }
        line()
        line("| threshold | precision | recall | wrong among accepted |")
        line("|---|---|---|---|")
        Seq(0.5, 0.8, 0.9, 0.95, 0.98, 0.99).foreach { t =>
          val acc = h.filter(_._2 >= t); val tp = acc.count(_._3); val allPos = h.count(_._3)
          line(f"| $t%.2f | ${if acc.isEmpty then Double.NaN else tp.toDouble / acc.size}%.4f | ${tp.toDouble / allPos}%.4f | ${acc.size - tp} of ${acc.size} |")
        }
        line()
        def js(x: Double) = if x.isNaN then play.api.libs.json.JsNull else play.api.libs.json.JsNumber(BigDecimal(x))
        Json.obj("auc" -> js(a), "brier" -> js(brier), "logLoss" -> js(logLoss), "reliability" -> JsArray(bins.filter(_._2 > 0).map {
          case (b, n, mp, o) => Json.obj("bin" -> b, "pairs" -> n, "meanPredicted" -> js(mp), "observed" -> js(o)) }))
    }

    /** The show-ratings cut: the lowest whose wrong share on the calibration split stays within today's rate, and what the held-out split reports of it. */
    private def showRatings(lfFit: Fitted): ShowCut = {
      // ── show-ratings threshold ──
      // A pair is "shown" when its probability clears the cut; it is WRONG when the pair is not one
      // film. The evaluated units are every labelled pair plus production's CONTRADICTED filings,
      // which are exactly the wrong ratings served today. The cut is the lowest whose wrong share
      // on the calibration split stays within today's measured wrong rate; the held-out split
      // reports what it does.
      def shown(which: String): Seq[(Double, Boolean)] = units(shownRows, which, lfFit.probability)
      val calShown = shown("calibration"); val testShown = shown("test")
      // The lowest cut whose wrong share's one-sided 95% upper bound (not its point estimate, which
      // the held-out split does not reproduce) stays within today's rate.
      val showT = calShown.map(_._1).distinct.sorted.find { t => val (w, n) = wrongAt(calShown, t); n > 0 && upper95(w, n) <= todayWrong }.getOrElse(1.0)
      val (tw, tn) = wrongAt(testShown, showT)
      val testSame = testShown.count(_._2)
      val testContradicted = units(contradictedPairs, "test", lfFit.probability)
      // Per decision: the top candidate of each held-out family and film, as the resolver picks it.
      val testDecisions: Seq[(Double, Boolean)] = data.flatMap(_.lf).filter(p => split(p.obs) == "test").groupBy(_.obs).toSeq.flatMap { case (i, ps) =>
        evidence.get(i).filter(e => e.positive(Set.empty, 2) || e.contradicted).flatMap { ev =>
          val top = ps.maxBy(p => (lfFit.probability(p.measures), -p.tmdbId))
          if ev.contradicted && top.tmdbId != ev.tmdbId then None // the right film is unknown: not scored
          else Some((familyOf(i), ev.tmdbId, top.tmdbId, lfFit.probability(top.measures), !ev.contradicted && top.tmdbId == ev.tmdbId))
        }
      }.distinct.map(d => d._4 -> d._5)
      line("### Show-ratings threshold")
      line()
      line(f"Target: among pairs whose ratings would be shown, the wrong share must not exceed today's measured wrong rate, ${100 * todayWrong}%.2f%%.")
      line(f"Derived on the calibration split: p ≥ $showT%.4f. Held out: $tw wrong of $tn shown (${if tn == 0 then 0.0 else 100.0 * tw / tn}%.3f%%); recall of same-film units ${100.0 * testShown.count(x => x._2 && x._1 >= showT) / math.max(1, testSame)}%.1f%%; production's contradicted filings shown: ${testContradicted.count(_._1 >= showT)} of ${testContradicted.size}.")
      line()
      line("| p ≥ | held-out units shown | wrong | wrong rate | per-decision: shown / wrong |")
      line("|---|---|---|---|---|")
      Seq(0.5, 0.8, 0.9, 0.95, showT, 0.99).distinct.sorted.foreach { t =>
        val (w, n) = wrongAt(testShown, t); val (dw, dn) = wrongAt(testDecisions, t)
        line(f"| $t%.4f | $n | $w | ${if n == 0 then 0.0 else 100.0 * w / n}%.3f%% | $dn / $dw |")
      }
      line()
      ShowCut(showT, tw, tn, testShown, testSame)
    }

    /** The score below which a pair is cannot-linked, per scope: listing-film then listing-listing, with their held-out measures. */
    private def cannotLinkThresholds(lfFit: Fitted): ((Double, Map[String, Double]), (Double, Map[String, Double])) = {
      def clThreshold(f: Fitted, rows: Seq[Row]): (Double, Map[String, Double]) = {
        val cal = units(rows, "calibration", f.probability)
        val pos = cal.filter(_._2).map(_._1).sorted.toIndexedSeq
        // Certified (the default): below every same-film unit of the calibration split. With an
        // explicit epsilon: the largest cut whose share of same-film units below it keeps its
        // one-sided 95% upper bound under epsilon.
        val cut = cfg.epsilon match {
          case None      => pos.headOption.getOrElse(0.0)
          case Some(eps) => (0 to pos.size).reverse.find(i => upper95(i, pos.size) <= eps).map(i => if i == 0 then pos.headOption.getOrElse(0.0) else pos(i - 1)).getOrElse(0.0)
        }
        val test = units(rows, "test", f.probability)
        val fp = test.count(t => t._2 && t._1 < cut); val np = test.count(_._2)
        val tn = test.count(t => !t._2 && t._1 < cut); val nn = test.count(!_._2)
        cut -> Map("heldOutFalseVeto" -> fp.toDouble / math.max(1, np), "heldOutFalseVetoUpper95" -> upper95(fp, np),
          "heldOutTrueVeto" -> tn.toDouble / math.max(1, nn), "heldOutSame" -> np.toDouble, "heldOutDifferent" -> nn.toDouble)
      }
      val (lfCl, lfClM) = clThreshold(lfFit, lf2)
      val (llCl, llClM) = clThreshold(llFit, ll2)
      line("### Cannot-link score thresholds")
      line()
      line(cfg.epsilon.fold("Certified: each cut sits below every same-film unit of the calibration split.")(e => f"Error bound ε = $e%.4f (one-sided 95%% upper bound of the false-veto rate)."))
      line(f"- listing ↔ film: p < $lfCl%.5f — held-out false veto ${100 * lfClM("heldOutFalseVeto")}%.3f%% (≤ ${100 * lfClM("heldOutFalseVetoUpper95")}%.3f%%), vetoes ${100 * lfClM("heldOutTrueVeto")}%.1f%% of different-film units.")
      line(f"- listing ↔ listing: p < $llCl%.5f — held-out false veto ${100 * llClM("heldOutFalseVeto")}%.3f%% (≤ ${100 * llClM("heldOutFalseVetoUpper95")}%.3f%%), vetoes ${100 * llClM("heldOutTrueVeto")}%.1f%% of different-film units.")
      line()
      ((lfCl, lfClM), (llCl, llClM))
    }

    /** Today's vetoes, measured on each scope's rows, and the bare-listing home. */
    private def existingVetoes(): (Seq[JsObject], Seq[JsObject]) = {
      def existing(title: String, vetoes: Seq[(String, Map[String, Measure] => Boolean, Set[String])], rows: Int => Seq[Row]): Seq[JsObject] = {
        val rs = ruleRows(rows)
        line(s"### Today's vetoes, measured ($title)")
        line()
        line("| veto | fires on same-film (false veto) | upper 95% | fires on different-film (true veto) | per country false veto | verdict |")
        line("|---|---|---|---|---|---|")
        vetoes.map { case (name, pred, uses) =>
          def stats(sub: Seq[Row]) =
            unitStats(pred, sub.iterator.flatMap(r => r.label(uses).observed(y => (r.unit, r.measures, y))).toIndexedSeq)
          val st = stats(rs)
          val perCountry = rs.groupBy(_.country).toSeq.sortBy(_._1).map { case (c, sub) => val s = stats(sub); f"$c ${s.fp}/${s.pos}" }.mkString(", ")
          val verdict =
            if st.fp == 0 then "certified: never fired on a same-film unit"
            else if st.upper <= todayWrong then f"within today's wrong rate (${st.fp} false vetoes), an ordinary negative weight rather than a cannot-link"
            else "too strict: vetoes true matches beyond today's wrong rate"
          line(f"| $name | ${st.fp} of ${st.pos} (${100 * st.falseVeto}%.3f%%) | ${100 * st.upper}%.3f%% | ${st.tn} of ${st.neg} (${100 * st.trueVeto}%.2f%%) | $perCountry | $verdict |")
          Json.obj("veto" -> name, "falseVetoes" -> st.fp, "same" -> st.pos, "trueVetoes" -> st.tn, "different" -> st.neg,
            "falseVetoUpper95" -> st.upper, "verdict" -> verdict)
        }
      }
      val lfExisting = existing("listing ↔ film", ExistingLf, lfRows)
      line()
      val llExisting = existing("listing ↔ listing", ExistingLl, llRows)
      line()
      // The bare-listing home: a must-link, measured as how often a bare listing is the film its
      // exact-titled sibling is.
      val bare = ruleRows(llRows).filter { r =>
        cat(r.measures, "title").contains("exact") &&
          r.measures.get("year.delta").exists(_.isInstanceOf[Missing]) && r.measures.get("runtime.delta").exists(_.isInstanceOf[Missing])
      }.flatMap(_.label(Set.empty).observed(identity))
      line(f"Bare-listing home (must-link): of ${bare.size} labelled exact-title pairs where a side publishes neither year nor runtime, ${bare.count(identity)} are one film (${100.0 * bare.count(identity) / math.max(1, bare.size)}%.2f%%).")
      line()
      (lfExisting, llExisting)
    }

    private def derivedRules(): (Seq[CannotLinkRule], Seq[CannotLinkRule]) = {
      def derive(scope: String, rows: Int => Seq[Row], categorical: Seq[Atom], numeric: Seq[String],
                 existingPreds: Seq[(String, Map[String, Measure] => Boolean, Set[String])]): Seq[CannotLinkRule] = {
        val fitRows = ruleRows(rows).filter(_.split != "test")
        line(s"### Derived cannot-link rules ($scope)")
        line()
        line("| rule | fit: false veto (Bonferroni bound) | fit: true veto | held out: false veto | held out: true veto | covered by today's vetoes |")
        line("|---|---|---|---|---|---|")
        learnRules(scope, rows, categorical, numeric, cfg.epsilon).map { case (rule, atoms, st, ts) =>
          val negs = fitRows.filter(r => r.label(Set.empty) == PairLabel.Different && atoms.forall(_.holds(r.measures)))
          val covered = negs.count(r => existingPreds.exists(_._2(r.measures)))
          line(f"| ${rule.name} | ${st.fp}/${st.pos} (${100 * st.upper}%.3f%%) | ${st.tn}/${st.neg} (${100 * st.trueVeto}%.2f%%) | ${ts.fp}/${ts.pos} (${100 * ts.falseVeto}%.3f%%) | ${ts.tn}/${ts.neg} (${100 * ts.trueVeto}%.2f%%) | $covered of ${negs.size} |")
          rule
        }
      }
      val lfRules = derive(IdentityMeasures.ListingFilm, lfRows, LfCatAtoms, LfRuleNumbers, ExistingLf)
      line()
      val llRules = derive(IdentityMeasures.ListingListing, llRows, LlCatAtoms, LlRuleNumbers, ExistingLl)
      line()
      (lfRules, llRules)
    }

    /** What a stricter corroboration bar (k=3) moves, over everything and per country. */
    private def sensitivities(lfFit: Fitted): Unit = {
      def sensitivity(a: Fitted, b: Fitted, name: String): Unit = {
        val diffs = a.tables.flatMap { t =>
          val o = b.tables.find(_.signal == t.signal).get.weights
          def point(ws: SignalWeights, x: Double) = ws.weight(Some(Number(x)))
          val numeric = t.weights.bins.map(bin => (s"${t.signal}[${edge(bin.atLeast)}..${edge(bin.atMost)}]", bin.weight,
            point(o, bin.atLeast.orElse(bin.atMost).getOrElse(0.0)), bin.positives + bin.negatives))
          val cats = t.weights.categories.toSeq.map { case (v, w) => (s"${t.signal}=$v", w, o.categories.getOrElse(v, 0.0),
            t.weights.counts.get(v).map(_.sum).getOrElse(0)) }
          numeric ++ cats
        }.filter(_._4 >= 30).filter { d =>
          // Only weights the stricter fit also measured on at least 30 units.
          val t = b.tables.find(tb => d._1.startsWith(tb.signal + "[") || d._1.startsWith(tb.signal + "=")).get.weights
          t.bins.exists(bin => d._1.endsWith(s"[${edge(bin.atLeast)}..${edge(bin.atMost)}]") && bin.positives + bin.negatives >= 30) ||
            t.counts.get(d._1.dropWhile(_ != '=').drop(1)).exists(_.sum >= 30) || d._1.contains("[")
        }
        if diffs.sizeIs < 3 then { line(s"- $name: fewer than 3 comparable weights"); return }
        val deltas = diffs.map(d => math.abs(d._2 - d._3))
        val (xs, ys) = (diffs.map(_._2), diffs.map(_._3))
        val (mx, my) = (xs.sum / xs.size, ys.sum / ys.size)
        val corr = xs.zip(ys).map { case (x, y) => (x - mx) * (y - my) }.sum /
          math.sqrt(xs.map(x => (x - mx) * (x - mx)).sum * ys.map(y => (y - my) * (y - my)).sum)
        val sameSign = diffs.count(d => math.signum(d._2) == math.signum(d._3))
        line(f"- $name: ${diffs.size} weights with ≥30 units; same sign ${sameSign}/${diffs.size}; mean |Δ| ${deltas.sum / deltas.size}%.3f, max |Δ| ${deltas.max}%.3f (${diffs.maxBy(d => math.abs(d._2 - d._3))._1}), correlation $corr%.4f.")
        val bySignal = diffs.groupBy(d => d._1.takeWhile(c => c != '[' && c != '=')).toSeq.sortBy(_._1).map { case (sig, ds) =>
          f"$sig ${ds.count(d => math.signum(d._2) == math.signum(d._3))}/${ds.size} same sign, mean |Δ| ${ds.map(d => math.abs(d._2 - d._3)).sum / ds.size}%.2f"
        }
        line(s"  - per signal: ${bySignal.mkString("; ")}")
        diffs.sortBy(d => -math.abs(d._2 - d._3)).take(3).foreach(d => line(f"  - ${d._1}: k=2 ${d._2}%+.2f, k=3 ${d._3}%+.2f (${d._4} units)"))
      }
      line("### Sensitivity: corroboration bar k=3 against k=2")
      line()
      sensitivity(lfFit, lfFit3, "listing ↔ film")
      sensitivity(llFit, llFit3, "listing ↔ listing")
      // The k=3 set is mostly DE/ES (they publish year, director and original title); a WITHIN-
      // country comparison separates contamination from that change of composition.
      val lf3 = lfRows(3)
      Seq("de", "us", "uk").foreach { c =>
        sensitivity(fit(IdentityMeasures.ListingFilm, LfSignals, lf2.filter(_.country == c)),
          fit(IdentityMeasures.ListingFilm, LfSignals, lf3.filter(_.country == c)), s"listing ↔ film, $c only")
      }
      line()
    }

    /** Contradicted production filings, and the imdb and rating-page cross-checks, written for healing. */
    private def contradictedFilings(): Unit = {
      val contradictedTsv = new StringBuilder("country\tvenue\ttitle\tlisting year\tlisting directors\tprod film\ttmdbId\ttmdb title\ttmdb year\ttmdb directors\tdenials\tagreements\n")
      val detailsOf: Map[String, Int => Option[Details]] = data.map(d => d.code -> d.details).toMap
      contradicted.toSeq.sortBy(e => (obsAll(e._1).country, obsAll(e._1).listing.title)).foreach { case (i, ev) =>
        val o = obsAll(i); val d = detailsOf(o.country)(ev.tmdbId)
        contradictedTsv.append(Seq(o.country, o.venue, o.listing.rawTitle.getOrElse(o.listing.title), o.listing.statedYear.fold("")(_.toString),
          o.listing.directors.mkString(", "), o.prodFilm.getOrElse(""), ev.tmdbId.toString, d.fold("")(_.film.title),
          d.flatMap(_.film.year).fold("")(_.toString), d.flatMap(_.film.directors).getOrElse(Nil).mkString(", "),
          ev.deny.toSeq.sorted.mkString(","), ev.agree.toSeq.sorted.mkString(",")).mkString("\t")).append('\n')
      }
      // Films whose production imdbId is not TMDB's, and rating pages whose slug year is not TMDB's.
      val crossChecks = new StringBuilder("country\tprod film\ttmdbId\ttmdb year\ttmdb imdb\tprod imdb\trating url\treason\n")
      data.foreach { d =>
        d.prodFilms.values.toSeq.sortBy(_.id).foreach { f =>
          f.tmdbId.flatMap(d.details).foreach { det =>
            if f.imdbId.isDefined && det.imdbId.isDefined && f.imdbId != det.imdbId then
              crossChecks.append(s"${d.code}\t${f.id}\t${det.id}\t${edge(det.film.year)}\t${det.imdbId.get}\t${f.imdbId.get}\t\timdb differs\n")
            f.ratingUrls.foreach { u =>
              val slugYear = """[-_](\d{4})/?$""".r.findFirstMatchIn(u).map(_.group(1).toInt)
              if slugYear.exists(y => det.film.year.exists(ty => math.abs(ty - y) > 1)) then
                crossChecks.append(s"${d.code}\t${f.id}\t${det.id}\t${edge(det.film.year)}\t${det.imdbId.getOrElse("")}\t${f.imdbId.getOrElse("")}\t$u\trating page year differs\n")
            }
          }
        }
      }
      Files.writeString(cfg.reportDir.resolve("contradicted-prod-resolutions.tsv"), contradictedTsv.toString)
      Files.writeString(cfg.reportDir.resolve("prod-cross-check-mismatches.tsv"), crossChecks.toString)
      val contradictedFilms = contradicted.values.map(e => e.tmdbId).toSet.size
      line(s"Contradicted production filings: ${contradicted.size} listings on $contradictedFilms tmdbIds (`contradicted-prod-resolutions.tsv`); " +
        s"${crossChecks.count(_ == '\n') - 1} imdb / rating-page cross-check mismatches (`prod-cross-check-mismatches.tsv`).")
      line()
    }

    /** The held-out pairs the fitted models get wrong, for reading. */
    private def heldOutErrors(lfFit: Fitted): Unit = {
      val samples = new StringBuilder("scope\tp\tlabel\tcountry\tvenue\ttitle\tother\twhy\n")
      lf2.zip(data.flatMap(_.lf)).iterator.filter(_._1.split == "test").foreach { case (r, pr) =>
        r.label(Set.empty).observed { y =>
          val p = lfFit.probability(r.measures)
          if (p >= 0.5) != y then {
            val o = obsAll(pr.obs)
            samples.append(s"listing-film\t${"%.4f".format(p)}\t$y\t${o.country}\t${o.venue}\t${o.listing.rawTitle.getOrElse(o.listing.title)}\ttmdb ${pr.tmdbId}\t" +
              s"${IdentityCalibration(version = "", scopes = Map(IdentityMeasures.ListingFilm -> lfFit.model)).explain(IdentityMeasures.ListingFilm, r.measures, 8)}\n")
          }
        }
      }
      ll2.zip(data.flatMap(_.ll)).iterator.filter(_._1.split == "test").foreach { case (r, pr) =>
        r.label(Set.empty).observed { y =>
          val p = llFit.probability(r.measures)
          if (p >= 0.5) != y then {
            val (a, b) = (obsAll(pr.a), obsAll(pr.b))
            samples.append(s"listing-listing\t${"%.4f".format(p)}\t$y\t${a.country}\t${a.venue} / ${b.venue}\t${a.listing.rawTitle.getOrElse(a.listing.title)}\t${b.listing.rawTitle.getOrElse(b.listing.title)}\t" +
              s"${IdentityCalibration(version = "", scopes = Map(IdentityMeasures.ListingListing -> llFit.model)).explain(IdentityMeasures.ListingListing, r.measures, 8)}\n")
          }
        }
      }
      Files.writeString(cfg.reportDir.resolve("held-out-errors.tsv"), samples.toString)
    }

    /** The calibration artefact: both scopes' fits, their thresholds, the cannot-link rules and where it all came from. */
    private def writeArtefact(lfFit: Fitted, show: ShowCut, lfCut: (Double, Map[String, Double]), llCut: (Double, Map[String, Double]),
                              rules: Seq[CannotLinkRule]): Unit = {
      val (lfCl, lfClM) = lfCut
      val (llCl, llClM) = llCut
      val (showT, tw, tn, testShown, testSame) = (show.cut, show.wrong, show.shown, show.testShown, show.testSame)
      val clBasis = cfg.epsilon.fold("certified: below every same-film unit of the calibration split")(e => s"same-film units below it: one-sided 95% upper bound <= $e")
      val version = cfg.version
      val artefact = IdentityCalibration(
        version = version,
        scopes = Map(
          IdentityMeasures.ListingFilm -> lfFit.model.copy(thresholds = Map(
            "showRatings" -> Threshold(showT, Map("targetWrongRate" -> todayWrong,
              "heldOutWrongRate" -> (if tn == 0 then 0.0 else tw.toDouble / tn),
              "heldOutRecall" -> testShown.count(x => x._2 && x._1 >= showT).toDouble / math.max(1, testSame)),
              "lowest cut whose wrong share (labelled pairs + production's contradicted filings, per unit) on the calibration split has a one-sided 95% upper bound within today's measured wrong rate"),
            "cannotLink" -> Threshold(lfCl, lfClM, clBasis))),
          IdentityMeasures.ListingListing -> llFit.model.copy(thresholds = Map(
            "cannotLink" -> Threshold(llCl, llClM, clBasis)))),
        cannotLinks = rules,
        provenance = Map(
          "script" -> "scripts/identity-calibrate.sh (worker/Test/runMain scripts.IdentityCalibrate)",
          "corpora" -> "recorder run 36153174348: cinema-scrapes-<cc>.json.gz and enrichment-<cc> trees; hard-cluster corpora and responses",
          "production" -> cfg.prod.fold("not used")(p => s"read-only snapshot of movies + movie_slots (${p.getFileName})"),
          "labels" -> "production tmdbId corroborated by >= 2 independent signals (year ±1, director, original title, >= 2 other venues), none denying; negatives = the listing's other title-search results",
          "splits" -> "family = listings joined by title key or production film; murmur3(smallest ListingKey) mod 10: 0-4 train, 5-6 calibration, 7-9 test",
          "epsilon" -> cfg.epsilon.getOrElse((rules).map(_.falseVetoBound).maxOption.getOrElse(0.0)).toString,
          "epsilonBasis" -> cfg.epsilon.fold("certified: every rule fired on NO same-film unit of the fitting splits; epsilon is the largest Bonferroni-corrected upper bound that certifies (the tightest the data can prove)")(_ => "given on the command line"),
          "todayWrongRate" -> f"$todayWrong%.5f"))
      Files.createDirectories(cfg.weightsOut.getParent)
      Files.writeString(cfg.weightsOut, Json.prettyPrint(Json.toJson(artefact)) + "\n")
    }

    /** The labelled listings and the held-out pairs, gzipped, for the benchmark. */
    private def writeLabels(): Unit = {
      val version = cfg.version
      Files.createDirectories(cfg.labelsOut.getParent)
      val out = new BufferedWriter(new OutputStreamWriter(new GZIPOutputStream(Files.newOutputStream(cfg.labelsOut)), StandardCharsets.UTF_8))
      try {
        val labelled = evidence.filter { case (_, e) => e.positive(Set.empty, 2) || e.contradicted }.keys.toSeq.sorted
        val negatives = data.flatMap(_.lf).groupMap(_.obs)(_.tmdbId)
        val listingsJs = labelled.map { i =>
          val o = obsAll(i); val e = evidence(i)
          Json.obj("id" -> i, "country" -> o.country, "venue" -> o.venue, "listingKey" -> o.listingKey, "title" -> o.listing.title,
            "rawTitle" -> o.listing.rawTitle, "originalTitle" -> o.listing.originalTitle, "year" -> o.listing.year,
            "runtime" -> o.listing.runtime, "directors" -> o.listing.directors, "filmUrl" -> o.filmUrl,
            "family" -> familyOf(i), "split" -> split(i), "tmdbId" -> e.tmdbId,
            "status" -> (if e.contradicted then "contradicted" else "corroborated"),
            "corroborated3" -> e.positive(Set.empty, 3),
            "agree" -> e.agree.toSeq.sorted, "deny" -> e.deny.toSeq.sorted,
            "negatives" -> (if e.contradicted then Seq.empty[Int] else negatives.getOrElse(i, Nil).filter(_ != e.tmdbId).distinct.sorted))
        }
        // Pairs of the held-out split only: the benchmark reads nothing else, and the fitting splits'
        // pairs are regenerated by this script (they would multiply the file for no reader).
        // At most 50 per unit (pair of families), the lowest by hash: a wide release's hundred
        // thousand same-film pairs add nothing the listing labels do not already say.
        val pairsJs = ll2.zip(data.flatMap(_.ll)).filter(_._1.split == "test")
          .flatMap { case (r, p) => r.label(Set.empty).observed(y => (r.unit, p, y)) }
          .groupBy(_._1).toSeq.sortBy(_._1)
          .flatMap { case (_, ps) => ps.sortBy(t => (MurmurHash3.stringHash(s"${t._2.a}|${t._2.b}"), t._2.a, t._2.b)).take(50) }
          .map { case (_, p, y) => Json.arr(p.a, p.b, y) }
        val doc = Json.obj(
          "version" -> version,
          "split" -> Json.obj("unit" -> "family: listings joined by title key or by production film (docs/design/identity-resolver.md §14)",
            "rule" -> "murmur3 stringHash of the family's smallest ListingKey, floorMod 10: 0-4 train, 5-6 calibration, 7-9 test",
            "benchmark" -> "use ONLY split == test"),
          "labels" -> "status corroborated: tmdbId is the film (>= 2 independent corroborators, no denial); contradicted: production's tmdbId is likely WRONG, never a positive; negatives: other films the listing's own title search returned",
          "listings" -> JsArray(listingsJs),
          "pairs" -> Json.obj("format" -> "[listing id a, listing id b, same film]; held-out split only, at most 50 per pair of families (every other pair follows from the listing labels)", "items" -> JsArray(pairsJs)))
        out.write(Json.stringify(doc))
      } finally out.close()
    }
  }
}

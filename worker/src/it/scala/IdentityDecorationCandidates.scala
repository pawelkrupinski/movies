package integration

import play.api.libs.json.Json
import services.identity.*
import services.identity.measures.*
import models.{ListingKey, TmdbId}
import services.titles.TitleContainment
import tools.{CommandLine, ConvergenceStorage, UnmatchedClusters}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import scala.collection.mutable
import scala.util.Try
import services.identity.vocabulary.TitleDecorations

/**
 * The PROGRAMME- AND FORMAT-DECORATION DETECTOR: proposes the decorations [[TitleDecorationsLearner.learn]] cannot see yet
 * ([[TitleDecorationsLearner.candidates]] — "Edukacja Młode Horyzonty", "2D PL LOLO", "Weekend Seniora z Kulturą" around films
 * no other listing bills), MEASURES them on the recorded full corpora, and keeps only those that take more listings
 * right and none wrong. Re-runnable as venues add programmes:
 *
 *   KINOWO_IDENTITY_FULL=pl,uk,de,es,us KINOWO_IDENTITY_CORPUS_DIR=<dir> KINOWO_FIXTURE_ROOT=<dir>
 *   [KINOWO_IDENTITY_LIVE_GAPS_TMDB_KEY=<key>] MONGODB_URI=<throwaway> MONGODB_DB=<unique>
 *   sbt "worker/IntegrationTest/runMain integration.IdentityDecorationCandidates --out <dir> [--write <artefact.json>]"
 *
 * The measure: every country's corpus resolved with the learned decorations (the baseline), then with every surviving
 * candidate beside them, in ROUNDS. Each listing whose film moved is put down to the candidates its own title (else a
 * cluster-mate's) carries, and judged: a listing the baseline left unmatched now taking a film is RIGHT or WRONG by
 * `identity-judgements.tsv` (the hand labels of the unmatched-cluster ratchet) or UNJUDGED; a listing the baseline matched that
 * moves at all is a MOVE — never accepted on this evidence. A candidate with a wrong take or a move is dropped and the
 * rest resolved again, until a round drops nothing (at most `--rounds`). What survives with a right take is KEPT: written
 * to `<out>/kept.json` as [[TitleDecorations.Learned]] entries and, with `--write`, merged into the resolver's artefact
 * (`TitleDecorationsLearner.accumulate` keeps them across a relearn). Unjudged takes are listed for a hand label, never counted.
 *
 * Only the model is measured — TMDB's searches (the recording, its gaps asked live with the live-gaps key) — not the
 * agreement stage's families: `UnmatchedClustersRatchetSpec`, re-captured, is the check that a kept decoration moves no
 * family's take wrong.
 */
object IdentityDecorationCandidates {

  final case class Judged(country: String, venue: String, rawTitle: String, before: String, after: String, verdict: String, by: Seq[String])

  val commandLine: CommandLine = CommandLine("IdentityDecorationCandidates", "Proposes title decorations and keeps those that take listings right and none wrong.",
    CommandLine.Value("out", "dir", "where kept.json, measured.tsv and training.tsv are written (required)"),
    CommandLine.Value("rounds", "n", "the most measuring rounds", default = Some("4")),
    CommandLine.Value("min-remainders", "n", "the fewest distinct remainders a candidate needs",
      default = Some(TitleDecorations.MinCandidateRemainders.toString)),
    CommandLine.Value("withhold", "all|n", "a hold-out measure: every learned run, or every n-th, left out"),
    CommandLine.Value("proposals", "tsv", "measure these proposals instead of detecting them"),
    CommandLine.Value("version", "v", "the version the kept decorations are noted with", default = Some("unversioned")),
    CommandLine.Value("write", "json", "the resolver artefact the kept decorations are merged into"))

  /** What one run was asked: its output directory, the rounds and remainders limits, the labels takes are judged by, and the rest of its arguments. */
  private final case class Run(arguments: CommandLine.Arguments, out: Path, rounds: Int, minRemainders: Int, labels: Seq[UnmatchedClusters.Label])

  private type Key   = (String, ListingKey)
  private type Taken = Map[Key, DecorationCorpora.Taken]

  /** The candidates measured, and the two signals that proposed them. */
  private final case class Proposed(candidates: Seq[TitleDecorations.Learned], recurring: Seq[TitleDecorations.Learned], aligned: Seq[TitleDecorations.Learned])

  /** What the measuring rounds ended with: every round's last judgements, the rounds run, whether one dropped nothing, every candidate ever dropped. */
  private final case class Rounds(judged: Seq[Judged], round: Int, settled: Boolean, badEver: Set[String])

  def main(args: Array[String]): Unit = {
    val arguments = commandLine.parseOrExit(args)
    val out  = arguments.requiredPath("out")
    val rounds = arguments.requiredInt("rounds")
    val minRemainders = arguments.requiredInt("min-remainders")
    val configuration = settings.ProcessConfiguration.resolve()
    val labels    = tools.IdentityJudgements.labels()
    val storages  = new tools.Collected[ConvergenceStorage]
    Files.createDirectories(out)
    try measure(new DecorationCorpora(configuration, storages), Run(arguments, out, rounds, minRemainders, labels))
    finally storages.foreach(s => Try(s.close()))
  }

  /** Proposes the candidates over the recorded corpora, measures them in rounds, keeps those that take listings right and none wrong. */
  private def measure(corpora: DecorationCorpora, run: Run): Unit = {
    val (arguments, out) = (run.arguments, run.out)
    val withheld = withheldRuns(arguments)
    val base = TitleDecorationsLearner.without(TitleDecorations.resolver, withheld.map(d => d.side -> d.decoration.split(" ").toSeq).toSet)
    LineFile.write(out.resolve("withheld.tsv"), "side\tdecoration\tfilms\tvenues", withheld.map(d => Seq[Any](d.side, d.decoration, d.films, d.venues).mkString("\t")))
    val baseline = corpora.resolveAll(base)
    val reference = if withheld.isEmpty then baseline else corpora.resolveAll(TitleDecorations.resolver)
    val proposed = proposeCandidates(corpora, run, base, baseline)
    val features = candidateFeatures(corpora, baseline, proposed)
    val score    = DecorationScore.fromResource()
    val rounds   = new Measuring(corpora, run, base, withheld, baseline, reference).rounds(proposed.candidates, features, score)
    val kept = writeOutcomes(run, proposed.candidates, features, score, rounds)
    println(s"${if rounds.settled then "settled" else "NOT settled"} after ${rounds.round} round(s): kept ${kept.size} decoration(s) → ${out.resolve("kept.json")}")
    arguments.path("write").filter(_ => kept.nonEmpty).foreach { artefact =>
      val earlier = Json.parse(Files.readString(artefact)).as[TitleDecorations.Artefact]
      val merged  = earlier.copy(decorations = TitleDecorationsLearner.accumulate(earlier.decorations, kept, corpora.records))
      Files.writeString(artefact, Json.prettyPrint(Json.toJson(merged)) + "\n")
      println(s"merged into $artefact")
    }
  }

  private def keyOf(d: TitleDecorations.Learned) = s"${d.side}:${d.decoration}"

  /** `--withhold all` (or `--withhold <n>`: every n-th learned edge run): a HOLD-OUT measure — the learned runs left
   *  out of the decorations this run resolves with, to see whether the detector finds them again. A withheld run's
   *  take that restores the film the full decorations give is `restored`, a good outcome. */
  private def withheldRuns(arguments: CommandLine.Arguments): Seq[TitleDecorations.Learned] = {
    val learned = TitleDecorations.fromResource(TitleDecorations.ResourcePath).toSeq.flatMap(_.decorations).filter(d => d.side != TitleDecorations.Tail)
    arguments.get("withhold").fold(Seq.empty[TitleDecorations.Learned]) {
      case "all" => learned
      case _     =>
        val every = arguments.requiredInt("withhold")
        learned.zipWithIndex.collect { case (d, i) if i % every == 0 => d }
    }
  }

  /** The candidates, from two signals — runs recurring around many inner titles, and runs one venue adds to a film another bills
   *  plain — or the `--proposals` given; written to `candidates.tsv`. */
  private def proposeCandidates(corpora: DecorationCorpora, run: Run, base: TitleDecorations, baseline: Taken): Proposed = {
    val titled = corpora.loaded.flatMap(l => l.listings.flatMap(x => Seq(x.title, x.rawTitle).distinct.map(x.venue -> _)))
    val recurring = TitleDecorationsLearner.candidates(titled, corpora.records, base, run.minRemainders)
    val clusters  = baseline.toSeq.filter(_._2.film.nonEmpty).groupMap { case ((cc, _), t) => (cc, t.cluster) }(_._1).values
      .map(_.flatMap(corpora.byKey.get).flatMap(x => Seq(x.title, x.rawTitle).distinct.map(x.venue -> _)))
    val aligned   = TitleDecorationsLearner.aligned(clusters, base)
    val signalOf  = (recurring.map(d => (d.side, d.decoration) -> "recurring") ++ aligned.map(d => (d.side, d.decoration) -> "aligned"))
      .groupMap(_._1)(_._2).view.mapValues(_.distinct.sorted.mkString("+")).toMap
    val supplied  = run.arguments.path("proposals").map(path => Files.readAllLines(path).toArray(Array.empty[String]).toSeq.drop(1).filter(_.nonEmpty)
      .map(_.split("\t", -1)).map(a => TitleDecorations.Learned(a(0), a(1), a(2).toInt, a(3).toInt, a(4).toInt, Nil, Some("given"))))
    val proposed  = supplied.getOrElse(recurring ++ aligned).groupBy(d => (d.side, d.decoration)).values.map(_.maxBy(_.films))
      .map(d => d.copy(measured = signalOf.get((d.side, d.decoration)))).toSeq.sortBy(d => (-d.films, d.side, d.decoration))
    println(s"proposed ${proposed.size} candidate decoration(s) (${recurring.size} recurring, ${aligned.size} aligned) from ${titled.size} listing titles, " +
      s"${corpora.records.size} record titles")
    LineFile.write(run.out.resolve("candidates.tsv"), "side\tdecoration\tsignal\tfilms\tvenues\ttitles\texamples",
      proposed.map(d => Seq[Any](d.side, d.decoration, d.measured.getOrElse(""), d.films, d.venues, d.titles, d.examples.mkString(" | ")).mkString("\t")))
    Proposed(proposed, recurring, aligned)
  }

  /** What the corpus says of each candidate ([[DecorationScore.Features]]), by candidate key. */
  private def candidateFeatures(corpora: DecorationCorpora, baseline: Taken, proposed: Proposed): Map[String, DecorationScore.Features] = {
    val byKey    = corpora.byKey
    val wanted   = proposed.candidates.map(d => (d.side, d.decoration.split(" ").toSeq)).toSet
    val carriers = byKey.toSeq.flatMap { case (k, x) =>
      Seq(x.title, x.rawTitle).distinct.map(TitleContainment.tokens).flatMap { ts =>
        (1 until ts.size).flatMap(n => Seq(("prefix", ts.take(n)) -> (k, ts.drop(n)), ("suffix", ts.takeRight(n)) -> (k, ts.dropRight(n)))).filter(e => wanted(e._1))
      }
    }.groupMap(_._1)(_._2)
    val matchedTitles = baseline.toSeq.filter(_._2.film.nonEmpty).flatMap { case (k, _) => Seq(byKey(k).title, byKey(k).rawTitle) }.map(TitleContainment.tokens).toSet
    val alignedFilms  = proposed.aligned.map(d => keyOf(d) -> d.films).toMap
    val recurringFilms = proposed.recurring.map(d => keyOf(d) -> d.films).toMap
    val formatWords   = services.titles.FormatTags.FormatToken.keySet
    def featuresOf(d: TitleDecorations.Learned): DecorationScore.Features = {
      val run    = d.decoration.split(" ").toSeq
      val carry  = carriers.getOrElse((d.side, run), Nil)
      val inners = carry.map(_._2).distinct
      val keys   = carry.map(_._1).distinct
      DecorationScore.Features(alignedFilms.getOrElse(keyOf(d), 0), recurringFilms.getOrElse(keyOf(d), 0), d.venues, d.side == "prefix", run.size,
        run.count(formatWords).toDouble / run.size, if inners.isEmpty then 0.0 else inners.count(matchedTitles).toDouble / inners.size,
        if keys.isEmpty then 0.0 else keys.count(k => baseline.get(k).exists(_.film.nonEmpty)).toDouble / keys.size)
    }
    proposed.candidates.map(d => keyOf(d) -> featuresOf(d)).toMap
  }

  /** The measuring rounds: each resolves the corpora with the candidates still alive, judges every listing whose film moved, and drops the candidates carrying a wrong take or a move. */
  private final class Measuring(corpora: DecorationCorpora, run: Run, base: TitleDecorations, withheld: Seq[TitleDecorations.Learned],
                                baseline: Taken, reference: Taken) {
    def rounds(proposed: Seq[TitleDecorations.Learned], features: Map[String, DecorationScore.Features], score: Option[DecorationScore]): Rounds = {
      val badEver  = mutable.Set.empty[String]
      var alive    = score.fold(proposed)(s => proposed.sortBy(d => -s.probability(features(keyOf(d)))))
      var judged   = Seq.empty[Judged]
      var round    = 0
      var settled  = false
      while !settled && round < run.rounds && alive.nonEmpty do {
        round += 1
        val runs = alive.map(d => d.side -> d.decoration.split(" ").toSeq)
        val now  = corpora.resolveAll(base.copy(prefixes = base.prefixes ++ runs.collect { case ("prefix", r) => r }, suffixes = base.suffixes ++ runs.collect { case ("suffix", r) => r }))
        judged = judgeMoves(now, alive)
        LineFile.write(run.out.resolve(s"round-$round.tsv"), "country\tvenue\trawTitle\tbefore\tafter\tverdict\tcandidates",
          judged.map(j => Seq(j.country, j.venue, j.rawTitle, j.before, j.after, j.verdict, j.by.mkString(", ")).mkString("\t")))
        val bad = judged.filter(j => j.verdict == "wrong" || j.verdict == "move").flatMap(_.by).toSet
        val unattributed = judged.count(j => (j.verdict == "wrong" || j.verdict == "move") && j.by.isEmpty)
        println(s"round $round: ${alive.size} candidate(s); ${judged.count(j => j.verdict == "right" || j.verdict == "restored")} right, ${judged.count(_.verdict == "wrong")} wrong, " +
          s"${judged.count(_.verdict == "move")} moved, ${judged.count(_.verdict == "unjudged")} unjudged; dropping ${bad.size}; $unattributed bad unattributed")
        settled = bad.isEmpty
        badEver ++= bad
        alive = alive.filterNot(d => bad(keyOf(d)))
      }
      Rounds(judged, round, settled, badEver.toSet)
    }

    /** Every listing whose film `now` moved from the baseline's, put down to the candidates its own title (else a cluster-mate's) carries, and judged. */
    private def judgeMoves(now: Taken, alive: Seq[TitleDecorations.Learned]): Seq[Judged] = {
      val membersOf = (taken: Taken) => taken.toSeq.groupMap { case ((cc, _), t) => (cc, t.cluster) }(_._1)
      val (before, after) = (membersOf(baseline), membersOf(now))
      now.toSeq.filter { case (k, t) => baseline.get(k).forall(_.film != t.film) }.map { case (k @ (cc, key), t) =>
        val was     = baseline.get(k).fold("")(_.film)
        val listing = corpora.byKey(k)
        def carried(x: Listing) = alive.filter(d => (Seq(x.title, x.rawTitle)).exists(title => TitleContainment.tokens(title).containsSlice(d.decoration.split(" ").toSeq)))
        val own = carried(listing)
        val by  = if own.nonEmpty then own else (before.getOrElse((cc, baseline.get(k).fold(-1)(_.cluster)), Nil) ++ after.getOrElse((cc, t.cluster), Nil))
          .flatMap(corpora.byKey.get).flatMap(carried).distinct
        Judged(cc, key.venue, key.rawTitle, was, s"${t.film} ${t.title}".trim, verdictOf(k, listing, t), by.map(d => s"${d.side}:${d.decoration}"))
      }.sortBy(j => (j.country, j.venue, j.rawTitle))
    }

    private def verdictOf(k: Key, listing: Listing, t: DecorationCorpora.Taken): String = {
      val (cc, key) = k
      val was       = baseline.get(k).fold("")(_.film)
      if withheld.nonEmpty && t.film.nonEmpty && reference.get(k).exists(_.film == t.film) then "restored"
      else if was.nonEmpty then "move"
      // a double programme matches neither of its works: a stripped banner must not make it a single film's
      else if services.identity.measures.ListingShape.billsSeveral(listing) || MultiFilmBill.billsTwoWorks(MeasuredListing(listing.title, Some(listing.rawTitle), decorations = base)) then "wrong"
      else UnmatchedClusters.verdict(UnmatchedClusters.Take(cc, key.venue, key.rawTitle, t.film.stripPrefix("tmdb:").toIntOption.filter(_ => t.film.startsWith("tmdb:")).map(TmdbId(_)),
        Option.when(t.film.startsWith("imdb:"))(t.film.stripPrefix("imdb:")), "", t.title), run.labels) match {
        case TakeJudgements.Verdict.Confirmed => "right"
        case TakeJudgements.Verdict.Denied    => "wrong"
        case TakeJudgements.Verdict.Unjudged  => "unjudged"
      }
    }
  }

  /** Writes every candidate's outcome — the fit's training rows (`training.tsv`: good, bad, or neither) and `measured.tsv` —
   *  and the kept ones to `kept.json`; the kept: a right take, nothing wrong or moved, and a score that accepts it. */
  private def writeOutcomes(run: Run, proposed: Seq[TitleDecorations.Learned], features: Map[String, DecorationScore.Features], score: Option[DecorationScore],
                            rounds: Rounds): Seq[TitleDecorations.Learned] = {
    val (out, badEver, settled) = (run.out, rounds.badEver, rounds.settled)
    val gains = rounds.judged.flatMap(j => j.by.map(_ -> j)).groupMap(_._1)(_._2)
    def rightOf(d: TitleDecorations.Learned) = gains.getOrElse(keyOf(d), Nil).count(j => j.verdict == "right" || j.verdict == "restored")
    def unjudgedOf(d: TitleDecorations.Learned) = gains.getOrElse(keyOf(d), Nil).count(_.verdict == "unjudged")
    val rows = proposed.map(d => DecorationScore.Row(keyOf(d), features(keyOf(d)), good = settled && !badEver(keyOf(d)) && rightOf(d) > 0, bad = badEver(keyOf(d))))
    Files.writeString(out.resolve("training.tsv"), (scripts.IdentityDecorationScoreFit.Header +: rows.sortBy(_.key).map(scripts.IdentityDecorationScoreFit.line))
      .mkString("", "\n", "\n"), StandardCharsets.UTF_8)
    val kept = proposed.filter(d => rows.exists(r => r.key == keyOf(d) && r.good) && score.forall(_.accepts(features(keyOf(d))))).map { d =>
      d.copy(measured = Some(s"${d.measured.getOrElse("")}: ${rightOf(d)} right, 0 wrong, 0 moved, ${unjudgedOf(d)} unjudged" +
        score.fold("")(s => f", score ${s.probability(features(keyOf(d)))}%.3f") + s" (${run.arguments.required("version")})"))
    }
    LineFile.write(out.resolve("measured.tsv"), "side\tdecoration\toutcome\tright\tunjudged\tscore\tfilms\tvenues\texamples",
      proposed.map { d =>
        val outcome = if badEver(keyOf(d)) then "bad" else if rightOf(d) > 0 then "good" else "none"
        Seq[Any](d.side, d.decoration, outcome, rightOf(d), unjudgedOf(d), score.fold("")(s => f"${s.probability(features(keyOf(d)))}%.3f"),
          d.films, d.venues, d.examples.mkString(" | ")).mkString("\t")
      })
    Files.writeString(out.resolve("kept.json"), Json.prettyPrint(Json.toJson(kept)) + "\n")
    kept
  }
}

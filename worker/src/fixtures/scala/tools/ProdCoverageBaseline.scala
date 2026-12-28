package tools

import play.api.libs.json.*

import java.nio.file.{Files, Path, Paths}

/**
 * What production had resolved for a country, captured at the same instant as its
 * corpus so the two describe the SAME repertoire.
 *
 * The convergence legs measure how much of a country's catalogue the pipeline can
 * identify and rate. That number only means something against a reference, and the
 * reference has to be production — but the suite must not reach production to get
 * it: prod has no public IP, every serious failure this suite has had came from
 * dragging data through a `flyctl proxy`, and a leg that phones home is neither
 * reproducible nor runnable offline.
 *
 * So the baseline is recorded where a prod connection ALREADY exists and is already
 * paid for: `RecordCorpusFixture`, which dumps `cinema_scrapes` nightly. Capturing
 * both from one connection is what makes them comparable — the corpus is a snapshot
 * of what was screening at instant T, and this is what prod had enriched for
 * exactly that set at exactly T. A baseline recorded separately would drift against
 * the corpus and turn the guard into a flake.
 *
 * COUNTED OVER THE FILMS SCREENING AT RECORD TIME, not the whole `movies`
 * collection, and that distinction is the whole point. Prod retains a film's row
 * after its last showtime passes — 204 of Poland's 931 rows on the day this was
 * written — so comparing a one-day corpus replay against the full collection reads
 * as a 20% shortfall that is really a back catalogue. Restricted to what is
 * actually screening, the same comparison came out at 741 films against 727.
 *
 * BOTH SIDES, and it took a failure to learn the second half. The replay has the
 * mirror-image tail — `cinema_scrapes` keeps a white venue's last content-bearing
 * scrape indefinitely, so its long-past showtimes still build films — and counting
 * those put Poland 31-40 films above production on every run the band ever made,
 * until it crossed 5% with nothing in the pipeline having moved. The run side is
 * now restricted the same way; see [[CorpusCoverage]].
 */
case class ProdCoverageBaseline(
  recordedAt:     java.time.Instant,
  films:          Int,
  tmdbId:         Int,
  imdbId:         Int,
  imdbRating:     Int,
  filmwebRating:  Int,
  metascore:      Int,
  rottenTomatoes: Int,
  /** Production's identity model on the same repertoire while it ran in shadow — recorded only before
   *  the cut-over, when the baseline's own counts were the old pipeline's (see [[ShadowCoverage]]). */
  shadow:         Option[ShadowCoverage] = None
) {

  /** The metrics by name, in report order — so a comparison walks them all rather
   *  than naming six fields and quietly forgetting the seventh when one is added. */
  def metrics: Seq[(String, Int)] = Seq(
    "films" -> films, "tmdbId" -> tmdbId, "imdbId" -> imdbId, "imdbRating" -> imdbRating,
    "filmwebRating" -> filmwebRating, "metascore" -> metascore, "rottenTomatoes" -> rottenTomatoes)

  /** This baseline without `withdrawn`'s coverage: production's films whose take a hand judgement calls wrong
   *  ([[ProdFilms.judgedWrong]]), still films but holding nothing on any other axis — as the replay, which
   *  withdraws those takes, counts them. */
  def withdrawing(withdrawn: Seq[ProdFilm]): ProdCoverageBaseline = {
    def less(axis: String, count: Int) = count - withdrawn.count(_.covered(axis))
    copy(tmdbId = less("tmdbId", tmdbId), imdbId = less("imdbId", imdbId), imdbRating = less("imdbRating", imdbRating),
      filmwebRating = less("filmwebRating", filmwebRating), metascore = less("metascore", metascore),
      rottenTomatoes = less("rottenTomatoes", rottenTomatoes))
  }

  /** This baseline without `withdrawn` at all: neither films nor coverage on any axis — production's side of a
   *  population the band leaves out on both sides ([[ProdFilms.takenPastTheModel]]). */
  def without(withdrawn: Seq[ProdFilm]): ProdCoverageBaseline =
    withdrawing(withdrawn).copy(films = films - withdrawn.size)
}

/**
 * What production's identity model decided for a country while it ran in SHADOW beside the old
 * pipeline: its latest shadow run, captured with the corpus by recorders before the cut-over
 * (2026-10-03). A leg replaying such a recording is judged against it, since the baseline beside it
 * is the old pipeline's; one recorded since carries none, its baseline being the model's own.
 *
 * Only identification: the shadow decides films and their TMDB match, and rates nothing. Counted over
 * every film the run decided, as the leg counts its whole corpus — both read the same intake, white
 * venues' last scrapes included, so neither needs the screening restriction the pipeline's side does.
 */
final case class ShadowCoverage(runAt: java.time.Instant, films: Int, tmdbId: Int) {

  /** The axes a run sits further from the shadow on than `tolerance` allows — identification only. */
  def divergences(run: ProdCoverageBaseline, tolerance: Double): Seq[String] =
    ProdCoverageBaseline.divergences(run, asBaseline, tolerance, ShadowCoverage.Axes)

  def report(run: ProdCoverageBaseline, tolerance: Double): Seq[String] =
    ProdCoverageBaseline.report(run, asBaseline, tolerance, ShadowCoverage.Axes)

  private def asBaseline = ProdCoverageBaseline(runAt, films, tmdbId, 0, 0, 0, 0, 0)
}

object ShadowCoverage {
  val Axes: Set[String] = Set("films", "tmdbId")

  private given instantFormat: Format[java.time.Instant] =
    Format(Reads.DefaultInstantReads, Writes.DefaultInstantWrites)
  given format: OFormat[ShadowCoverage] = Json.format[ShadowCoverage]
}

object ProdCoverageBaseline {

  private given instantFormat: Format[java.time.Instant] =
    Format(Reads.DefaultInstantReads, Writes.DefaultInstantWrites)
  given format: OFormat[ProdCoverageBaseline] = Json.format[ProdCoverageBaseline]

  /** Beside the corpus it was captured with, and shipped in the same archive — the
   *  two are only meaningful together, so they must not be able to arrive apart. */
  def pathFor(code: String): Path = pathIn(CorpusDirectory, code)

  private val CorpusDirectory: Path = Paths.get("test/resources/fixtures/corpus")

  /** [[pathFor]] under `directory` — a spec hands a temp directory in place of the checked-in corpus tree. */
  def pathIn(directory: Path, code: String): Path = directory.resolve(s"prod-coverage-$code.json")

  def exists(code: String): Boolean = Files.exists(pathFor(code))

  def write(code: String, baseline: ProdCoverageBaseline): Path = writeIn(CorpusDirectory, code, baseline)

  /** [[write]] into `directory` instead of the checked-in corpus tree. */
  def writeIn(directory: Path, code: String, baseline: ProdCoverageBaseline): Path = {
    val path = pathIn(directory, code)
    Files.createDirectories(path.getParent)
    Files.write(path, Json.prettyPrint(Json.toJson(baseline)).getBytes("UTF-8"))
    path
  }

  /** Production's films, counted: each axis the number of films holding a value on it. */
  def of(recordedAt: java.time.Instant, films: Seq[ProdFilm]): ProdCoverageBaseline = {
    def count(axis: String): Int = films.count(_.covered(axis))
    ProdCoverageBaseline(recordedAt, films.size, count("tmdbId"), count("imdbId"), count("imdbRating"),
      count("filmwebRating"), count("metascore"), count("rottenTomatoes"))
  }

  def read(code: String): Option[ProdCoverageBaseline] = readIn(CorpusDirectory, code)

  /** [[read]] from `directory` instead of the checked-in corpus tree. */
  def readIn(directory: Path, code: String): Option[ProdCoverageBaseline] =
    Option.when(Files.exists(pathIn(directory, code)))(Json.parse(Files.readAllBytes(pathIn(directory, code))).as[ProdCoverageBaseline])

  /**
   * Films' worth of difference that is never a finding, whatever the percentages say.
   *
   * A corpus and a production database are captured minutes apart at best and a day
   * apart at worst, so a handful of films differ between them by construction — one
   * whose last showtime passed, one a venue added since. On a full corpus that is
   * fractions of a percent and the relative band governs. On the ~100-film sample it
   * is not: each film is a whole percent, and a measured run came out 92 films against
   * production's 78 with the per-source counts almost exactly matching (tmdbId 68
   * vs 69, imdbId 65 vs 66). Judged on shares alone that reads as a 16% collapse; it
   * is capture skew.
   *
   * 15 because the skew observed across three countries and several runs topped out at
   * 14 films, and because the regressions this exists to catch are nothing like that
   * size — the fallback chain that broke the rating ladders put Poland 281 films from
   * production on one axis. The floor is well above the noise and far below anything
   * worth reporting.
   */
  val NoiseFloorFilms = 15

  private val AllAxes: Set[String] = ProdCoverageBaseline(java.time.Instant.EPOCH, 0, 0, 0, 0, 0, 0, 0).metrics.map(_._1).toSet

  /**
   * The floor for ONE axis. `films` keeps the whole [[NoiseFloorFilms]]: capture skew is a
   * count of films, and it lands on that axis whole. A downstream axis gets
   * `NoiseSigmas`·√(production's count), clamped to 3..[[NoiseFloorFilms]].
   *
   * √count because a rating axis is a count of films that each did or did not get the
   * rating: binomial, with a standard deviation of √(n·p·(1-p)) ≤ √(n·p) = √count. The two
   * sides are the same films, so run-minus-prod is driven by the few films that flip
   * between them, and its spread scales the same way.
   *
   * The multiplier is measured, not chosen: over the 3,204 downstream band lines of the
   * last 60 convergence and recording runs (every country, sample and full, 2026-09-18 to
   * 09-25) the widest skew was 1.42·√prod (Poland sample tmdbId, 59 against 71), p99 1.25.
   * A flat tenth of the count (the previous floor) fails 14 of those lines — the Poland
   * sample flipping between tmdbId, metascore and rottenTomatoes from one recording to the
   * next. The regression this has to keep catching sits above: MetascoreRatings dropping
   * every third film's score takes the sample from 26 to 17 against 28, 1.70·√28.
   */
  val NoiseSigmas = 1.5

  def noiseFloor(axis: String, prodCount: Int): Int =
    if axis == "films" then NoiseFloorFilms
    else math.min(NoiseFloorFilms, math.max(3, math.ceil(NoiseSigmas * math.sqrt(prodCount)).toInt))

  /** How far the run's share `a` sits from production's `b`, relative to `b`; any gap from a zero
   *  baseline is infinite — no share is within 5% of nothing. */
  private def relativeGap(a: Double, b: Double): Double =
    if b == 0.0 then (if a == 0.0 then 0.0 else Double.PositiveInfinity) else math.abs(a - b) / b

  /**
   * Each axis as `(name, run share, prod share, run count, prod count)`.
   *
   * ONE definition of what every axis is measured against, so the band and the report
   * can never disagree about whether a run passed. Identification is a share of the
   * FILMS; everything downstream is a share of the films that were IDENTIFIED — the
   * distinction `ratingsGivenTmdbId` already draws in the report, because "we could
   * not identify the film" and "we identified it and could not rate it" are different
   * failures with different fixes. Conflating them had Poland failing on `imdbRating`
   * and `filmwebRating` while rating 92.5% and 90.1% of what it had identified against
   * production's 93.0% and 91.7%: a healthy pipeline, flagged for a deficit one level
   * up. `films` is the one axis compared as a count — it IS the denominator.
   */
  private def axes(actual: ProdCoverageBaseline, prod: ProdCoverageBaseline, only: Set[String])
      : Seq[(String, Double, Double, Int, Int)] = {
    def share(count: Int, of: Int): Double = if of == 0 then 0.0 else count.toDouble / of
    actual.metrics.zip(prod.metrics).filter { case ((name, _), _) => only(name) }.map { case ((name, mine), (_, theirs)) =>
      val (a, b) =
        if name == "films" then       (actual.films.toDouble,        prod.films.toDouble)
        else if name == "tmdbId" then (share(mine, actual.films),    share(theirs, prod.films))
        else                       (share(mine, actual.tmdbId),   share(theirs, prod.tmdbId))
      (name, a, b, mine, theirs)
    }
  }

  /**
   * Every axis with the margin it has left, whether or not it failed.
   *
   * Printed on every run, deliberately, because a band that only speaks when it breaks
   * hides the thing most worth seeing: an axis drifting TOWARDS the line. Poland's
   * identification sat at 5.0% of a 5% band while the rating axes above it failed —
   * the root cause clearing the threshold by a hair while its symptoms were the ones
   * being reported. Silence would have said the run was fine.
   *
   * An axis inside the band but past four fifths of it is marked `NEARING`, so the
   * drift is legible in the log of a PASSING leg rather than discovered by a failing
   * one weeks later.
   */
  def report(actual: ProdCoverageBaseline, prod: ProdCoverageBaseline, tolerance: Double,
             only: Set[String] = AllAxes): Seq[String] =
    axes(actual, prod, only).map { case (name, a, b, mine, theirs) =>
      val off   = relativeGap(a, b)
      val apart = math.abs(mine - theirs)
      val note =
        if off > tolerance && apart > noiseFloor(name, theirs) then "OUT"
        else if off > tolerance * 0.8 && apart > noiseFloor(name, theirs) then "NEARING"
        else ""
      f"$name%-15s run=$mine%5d prod=$theirs%5d — ${100 * off}%5.1f%% of a ${100 * tolerance}%.0f%% band, " +
      f"$apart%3d film(s) apart $note"
    }

  /**
   * Which metrics sit further from production than `tolerance` allows, as report
   * lines — empty when every one is inside the band.
   *
   * Compared as a SHARE, not as raw counts — of each side's own film count for
   * identification, and of each side's own IDENTIFIED films for everything downstream. The corpus
   * is a snapshot and prod is live, so the two never hold quite the same number of
   * films; a raw comparison would fail on that alone and say nothing about
   * enrichment. `films` itself is the one metric compared as a count, because there
   * is nothing to take a share of — it IS the denominator.
   *
   * A ZERO baseline is compared strictly rather than proportionally: no share is
   * within 5% of nothing. That case is not hypothetical — production holds 0
   * `filmwebRating` for Germany and the UK because Filmweb is Poland-only, and the
   * harness's rating sweep was driving it anyway and reporting 972 and 1293. This
   * band is what would have caught that on the day it landed.
   */
  def divergences(actual: ProdCoverageBaseline, prod: ProdCoverageBaseline, tolerance: Double,
                  only: Set[String] = AllAxes): Seq[String] = {
    axes(actual, prod, only).flatMap { case (name, a, b, mine, theirs) =>
      val off = relativeGap(a, b)
      // Outside the relative band AND more than a few films apart. Either alone
      // misfires: the ratio is noise-dominated on a small corpus, and a raw count is
      // meaningless on a large one.
      val filmsApart = math.abs(mine - theirs)
      Option.when(off > tolerance && filmsApart > noiseFloor(name, theirs))(
        f"$name%-15s run=$mine%5d (${100 * a}%.1f${if name == "films" then "" else "%"}) " +
        f"prod=$theirs%5d (${100 * b}%.1f${if name == "films" then "" else "%"}) " +
        f"— off by ${100 * off}%.1f%%, band is ${100 * tolerance}%.0f%%")
    }
  }
}

package scripts

import tools.CommandLine
import models.{SourceData, TmdbId}
import play.api.libs.json.{JsObject, JsValue, Json}
import models.TitleSearch
import services.identity.{IdentityCalibration, StoredIdentityConfidence}
import services.identity.measures.{IdentityMeasures, PinnedGateMeasures}
import services.identity.vocabulary.Hit

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths}
import java.util.zip.GZIPInputStream
import scala.jdk.CollectionConverters.*

/**
 * What switching the rating gate on (`KINOWO_IDENTITY_RATING_GATE`) would hide, per country,
 * BEFORE it is switched: every rated film a venue lists that the gate
 * (`EvidenceRatingGate`, through [[StoredIdentityConfidence]]) would withhold, judged against
 * the calibration's labelled set — a hide of a film the labels corroborate is a FALSE hide, of one
 * they contradict a TRUE hide.
 *
 * Input: a read-only JSONL export of production rows, one file per country (`rows-<cc>.jsonl`:
 * `{country, id, tmdbId, rated, screening, tmdb: <slot>, venues: [{venue, <slot>}]}`, written
 * by a mongosh `find` over `movies` + `movie_slots` + `web_screenings`).
 *
 * With `--trees <dir of enrichment-<cc>/>`, a row whose TMDB slot stores no title searches is
 * measured from the recorded answers instead (`PinnedGateMeasures.titleSearch`, the pipeline's own
 * measure) — what a backfill would store — and `--plan <dir>` writes those measurements as
 * `title-searches-<cc>.jsonl` for `scripts/identity-gate/backfill-title-searches.js`.
 *
 * The gate reads its own pinned artefact (`IdentityCalibration.ratingGate`); `--weights <json>`
 * measures a candidate artefact instead, BEFORE it is copied over the pinned one.
 *
 *   sbt "worker/Test/runMain scripts.IdentityGateImpact [--weights JSON] [--trees DIR] [--plan DIR] rows-pl.jsonl rows-uk.jsonl …"
 */
object IdentityGateImpact {

  /** Listings the labels hold for the pipeline's own enrichment slots, not a venue's listing. */
  private val PseudoVenues = Set("TMDB", "IMDB", "EM", "IL KINO")

  final case class Label(tmdbId: Option[Int], status: String)

  private def slot(js: JsValue): SourceData = SourceData(
    title          = (js \ "title").asOpt[String],
    rawTitle       = (js \ "rawTitle").asOpt[String],
    originalTitle  = (js \ "originalTitle").asOpt[String],
    englishTitle   = (js \ "englishTitle").asOpt[String],
    releaseYear    = (js \ "releaseYear").asOpt[Int],
    runtimeMinutes = (js \ "runtimeMinutes").asOpt[Int],
    director       = (js \ "director").asOpt[Seq[String]].getOrElse(Nil),
    countries      = (js \ "countries").asOpt[Seq[String]].getOrElse(Nil))

  private def labels(path: Path): Map[(String, String, String), Seq[Label]] = {
    val in = new GZIPInputStream(Files.newInputStream(path))
    val js = try Json.parse(in) finally in.close()
    (js \ "listings").as[Seq[JsValue]].iterator
      .filterNot(l => PseudoVenues((l \ "venue").as[String]))
      .map(l => ((l \ "country").as[String], (l \ "venue").as[String], IdentityMeasures.key((l \ "title").as[String])) ->
        Label((l \ "tmdbId").asOpt[Int], (l \ "status").asOpt[String].getOrElse("")))
      .toSeq.groupMap(_._1)(_._2)
  }

  private def searches(js: JsValue): Seq[TitleSearch] = (js \ "titleSearches").asOpt[Seq[JsValue]].getOrElse(Nil).map(t =>
    TitleSearch((t \ "titleKey").as[String], (t \ "rank").asOpt[Int], (t \ "rivals").as[Int]))

  val commandLine: CommandLine = CommandLine("IdentityGateImpact", "What switching the rating gate on would hide, per country, judged by the labels.",
    CommandLine.Value("weights", "json", "a candidate artefact measured instead of the pinned rating gate"),
    CommandLine.Value("trees", "dir", "the enrichment-<cc>/ trees a row with no stored title search is measured from"),
    CommandLine.Value("plan", "dir", "where the title-searches-<cc>.jsonl backfill plan is written"))
    .withPositionals(CommandLine.Positional("rows", "the rows-<cc>.jsonl exports", repeatable = true))

  /** What every country's measure reads: the recorded-answer trees, the plan's directory, the artefact judged, the labelled set. */
  private final case class Gate(trees: Option[Path], plan: Option[Path], calibration: IdentityCalibration,
                                labelled: Map[(String, String, String), Seq[Label]])

  /** A rated film the gate hides, with the listings, search and verdict it was judged on. */
  private final case class Hidden(row: JsValue, venues: Seq[(String, services.identity.measures.MeasuredListing)], tmdbId: Int,
                                  probability: Double, verdict: String, found: Seq[TitleSearch])

  def main(args: Array[String]): Unit = {
    val arguments = commandLine.parseOrExit(args)
    // The gate's pinned artefact, or a candidate one (`--weights <json>`) measured before any copy.
    val calibration = arguments.path("weights").fold(IdentityCalibration.ratingGate)(p =>
      Json.parse(Files.readAllBytes(p)).as[IdentityCalibration])
    val gate = Gate(arguments.path("trees"), arguments.path("plan"), calibration,
      labels(Paths.get("test/resources/fixtures/identity/identity-labels.json.gz")))
    println(s"calibration ${calibration.version}; showRatings threshold " +
      calibration.scopes(IdentityMeasures.ListingFilm).thresholds("showRatings").probability)
    println("| country | listed films | rated | with a title search | hidden | hidden % of rated | labelled corroborated (false hides) | labelled contradicted (true hides) | unlabelled | unscored (tmdbId, no TMDB slot) |")
    arguments.positionals.flatMap(countryReport(gate, _)).foreach(println)
  }

  /** One country's table row (printed) and its example lines (returned, printed after every row). */
  private def countryReport(gate: Gate, file: String): Seq[String] = {
    val rows = Files.readAllLines(Paths.get(file), StandardCharsets.UTF_8).asScala.filter(_.trim.nonEmpty).map(Json.parse).toSeq
    val country = rows.headOption.fold("?")(r => (r \ "country").as[String])
    val listed  = rows.filter(r => (r \ "venues").as[Seq[JsValue]].nonEmpty)
    val rated   = listed.filter(r => (r \ "rated").as[Boolean])
    val measured = measuredSearches(gate, country, listed)
    gate.plan.foreach(writePlan(_, country, listed, measured))
    val hidden = hiddenFilms(gate, country, rated, measured)
    def count(v: String) = hidden.count(_.verdict == v)
    val unscored = rated.count(r => (r \ "tmdbId").asOpt[Int].isDefined && (r \ "tmdb").asOpt[JsObject].isEmpty)
    val searched = rated.count(r => measured.get((r \ "id").as[String]).exists(_.nonEmpty))
    println(f"| $country | ${listed.size} | ${rated.size} | $searched | ${hidden.size} | ${100.0 * hidden.size / math.max(1, rated.size)}%.1f%% | " +
      s"${count("corroborated")} | ${count("contradicted")} | ${count("unlabelled")} | $unscored |")
    val heading = s"\n### $country — hidden: the labelled ones, then 30 unlabelled (title [venue +n] · year/runtime/director any venue states · TMDB film · search rank/rivals · p · labels)"
    val (judged, unjudged) = hidden.partition(_.verdict != "unlabelled")
    heading +: (judged ++ scala.util.Random(7).shuffle(unjudged).take(30)).map(example)
  }

  /** What each row's TMDB slot stores, else what the recorded answers measure for it. */
  private def measuredSearches(gate: Gate, country: String, listed: Seq[JsValue]): Map[String, Seq[TitleSearch]] = {
    val answers = gate.trees.map(t => new IdentityCalibrationData.TmdbAnswers(Seq(t.resolve(s"enrichment-$country")).filter(Files.isDirectory(_)),
      Map.empty, IdentityCalibrationData.languageOf(models.Country.byCode(country).get)))
    listed.flatMap { r =>
      for
        tmdbId <- (r \ "tmdbId").asOpt[Int]
        tmdb   <- (r \ "tmdb").asOpt[JsObject]
      yield (r \ "id").as[String] -> {
        val stored = searches(tmdb)
        if stored.nonEmpty then stored
        else answers.fold(Seq.empty[TitleSearch]) { a =>
          val search = (q: String) => a.search(q).map(_.map(h => Hit(TmdbId(h.id), h.title, h.originalTitle, h.year, h.popularity)))
          (r \ "venues").as[Seq[JsValue]].map(v => StoredIdentityConfidence.listing(slot(v))).filter(_.title.trim.nonEmpty)
            .sortBy(l => (l.title, l.rawTitle.getOrElse(""))).distinctBy(l => IdentityMeasures.key(l.title))
            .flatMap(PinnedGateMeasures.titleSearch(_, TmdbId(tmdbId), search)).sortBy(_.titleKey)
        }
      }
    }.toMap
  }

  /** The backfill plan: the measurements of rows whose slot stores none, as `title-searches-<cc>.jsonl`. */
  private def writePlan(dir: Path, country: String, listed: Seq[JsValue], measured: Map[String, Seq[TitleSearch]]): Unit = {
    Files.createDirectories(dir)
    val lines = listed.flatMap(r => measured.get((r \ "id").as[String]).filter(_.nonEmpty).filter(_ => searches((r \ "tmdb").get).isEmpty)
      .map(ts => Json.stringify(Json.obj("filmId" -> (r \ "id").as[String], "tmdbId" -> (r \ "tmdbId").as[Int],
        "titleSearches" -> ts.map(t => Json.obj("titleKey" -> t.titleKey, "rivals" -> t.rivals) ++
          t.rank.fold(Json.obj())(k => Json.obj("rank" -> k)))))))
    Files.write(dir.resolve(s"title-searches-$country.jsonl"), lines.asJava, StandardCharsets.UTF_8)
  }

  private def hiddenFilms(gate: Gate, country: String, rated: Seq[JsValue], measured: Map[String, Seq[TitleSearch]]): Seq[Hidden] =
    rated.flatMap { r =>
      val venues = (r \ "venues").as[Seq[JsValue]].map(v => (v \ "venue").as[String] -> StoredIdentityConfidence.listing(slot(v)))
      val found  = measured.getOrElse((r \ "id").as[String], Nil)
      for
        tmdbId <- (r \ "tmdbId").asOpt[Int]
        tmdb   <- (r \ "tmdb").asOpt[JsObject]
        p      <- StoredIdentityConfidence.of(StoredIdentityConfidence.film(slot(tmdb)), venues, found, gate.calibration)
        if !gate.calibration.showsRatings(p)
      yield {
        val ls = venues.flatMap { case (venue, l) => gate.labelled.getOrElse((country, venue, IdentityMeasures.key(l.title)), Nil) }
          .filter(_.tmdbId.forall(_ == tmdbId))
        val verdict =
          if ls.exists(_.status == "contradicted") then "contradicted"
          else if ls.exists(_.status == "corroborated") then "corroborated"
          else "unlabelled"
        Hidden(r, venues, tmdbId, p, verdict, found)
      }
    }

  private def example(hidden: Hidden): String = {
    val venues = hidden.venues
    val (venue, l) = venues.head
    val t = slot((hidden.row \ "tmdb").get)
    val facts = Seq(venues.flatMap(_._2.year).distinct.mkString("/"), venues.flatMap(_._2.runtime).distinct.mkString("/"),
      venues.flatMap(_._2.directors).distinct.take(2).mkString("/")).mkString(" · ")
    val search = hidden.found.find(_.titleKey == IdentityMeasures.key(l.title)).fold("no search")(s => s"rank ${s.rank.fold("-")(_.toString)} rivals ${s.rivals}")
    f"- ${l.title} [$venue${if venues.size > 1 then s" +${venues.size - 1}" else ""}] · $facts · ${hidden.tmdbId} ${t.title.getOrElse("")} (${t.originalTitle.getOrElse("")}) ${t.releaseYear.fold("")(_.toString)} ${t.runtimeMinutes.fold("")(_.toString)}m ${t.director.take(1).mkString} · $search · ${hidden.probability}%.2f · ${hidden.verdict}"
  }
}

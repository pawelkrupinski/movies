package integration

import models.Country
import org.mongodb.scala.MongoClient
import services.identity.MirrorWorld
import services.identity.measures.Resolution
import services.identity.vocabulary.VoterFamily
import services.titles.TitleNormalizer
import services.tmdb.{FamilyAnswerStore, TmdbKind, TmdbStore}
import tools.CommandLine

/**
 * MEASUREMENT (docs/design/search-filing-ids.md, sections 3 and 5): what one TMDB search filed costs the agreement
 * phase's tick, in process, over the LOCAL prod mirror (`mongodb://127.0.0.1:28017`, read-only; run
 * `scripts/local-mirror/freshness <cc>` first). The country's corpus as the mirror holds it now ([[MirrorWorld]]), each
 * store document read once and kept as the worker's document cache keeps it; the model's whole resolution of it; prod's
 * kept verdicts and family answers; the live stage as the worker builds it -- budgeted, its TMDB searches asked into the
 * shadow's index ([[SearchFilingShadow]]) -- applied until its backlog is read. Then `--ticks` ticks of each kind, each
 * handing three decisions over as new objects (a re-scrape's), medians of allocation (this thread) and wall time:
 *  - `quiet`: the version moved by a family answer filed that no verdict reads;
 *  - `search filed`: the version moved by a TMDB search filed that no verdict reads -- under the shared id
 *    ([[services.identity.vocabulary.Dependency.QueryFiled]]) every kept receipt's searches are read again.
 * Prints the shadow's counts (moved receipts its per-search filings reached / missed) and the size of its index. The
 * BEFORE figure of stage 2's switch is this run's `search filed` line; the switch is measured again on the same harness.
 * `--no-shadow` builds the stage as it was before stage 1 (searches asked untracked, no shadow): the shadow's own cost.
 * Nothing is written anywhere: the mirror is read through a layer that keeps every write in memory.
 *
 *   scripts/sbt-warm "worker/IntegrationTest/runMain integration.AgreementSearchFilingCost --country de [--ticks 30]"
 */
object AgreementSearchFilingCost {

  val commandLine: CommandLine = CommandLine("AgreementSearchFilingCost", "Measures what a TMDB search filed costs the agreement stage's tick.",
    CommandLine.Value("country", "cc", "the mirror's country (required)"), CommandLine.Value("ticks", "n", "ticks of each kind", default = Some("30")),
    CommandLine.Flag("no-shadow", "the stage as it was before the shadow: searches asked untracked, nothing counted"))

  def main(args: Array[String]): Unit = {
    val parsed  = commandLine.parseOrExit(args)
    val code    = parsed.required("country")
    val ticks   = parsed.requiredInt("ticks")
    val country = Country.all.find(_.code == code).getOrElse(sys.error(s"no country $code"))
    val client  = MongoClient("mongodb://127.0.0.1:28017/?directConnection=true")
    // the program's one wall clock: the mirror's moment it measures
    val clock   = java.time.Clock.systemUTC()
    try measure(client, country, ticks, clock, shadowed = !parsed.flag("no-shadow")) finally client.close()
  }

  private def measure(client: MongoClient, country: Country, ticks: Int, clock: java.time.Clock, shadowed: Boolean): Unit = {
    val db       = client.getDatabase(settings.MongoMirror.databaseFor(country.mongoDb))
    val world    = MirrorWorld.at(db, country, clock.instant(), TitleNormalizer.forCountry(country))
    val live     = new ShadowedAgreementStage(db, country, world, shadowed)
    println(f"[$country] ${world.listings.size} listings, ${live.resolution.decisions.size} decisions resolved in ${live.resolvedSeconds}%.0f s")
    val settling = tools.Stopwatch.start()
    val applies  = live.settled()
    println(f"[$country] settled in $applies applies, ${settling.seconds}%.0f s: ${live.verdicts.all().size} verdicts kept, ${live.reads.keys} documents in the search index")
    val (resolution, stage, families, feed, byKey) = (live.resolution, live.stage, live.families, live.feed, live.byKey)

    // a re-scrape's three decisions handed over as new objects each tick, round the unmatched ones
    val unmatched = resolution.decisions.indices.filter(i => resolution.decisions(i).film.isEmpty)
    var turn      = 0
    def handedOver(): Resolution = {
      val picked = (0 until 3).map(k => unmatched((turn * 3 + k) % unmatched.size)).toSet
      turn += 1
      resolution.copy(decisions = resolution.decisions.zipWithIndex.map { case (d, i) => if (picked(i)) d.copy()(d.trace) else d })
    }
    def tick(moved: Int => Unit): Seq[(Long, Long)] = (1 to ticks).map { n =>
      moved(n)
      val model = handedOver()
      val wall  = tools.Stopwatch.start()
      val (_, bytes) = tools.costs.AllocationMeter.of(stage.apply(model, byKey.get, families.version))
      (bytes, (wall.seconds * 1e9).toLong)
    }
    def median(xs: Seq[Long]): Long = xs.sorted.apply(xs.size / 2)
    def report(kind: String, measured: Seq[(Long, Long)]): Unit =
      println(f"cost\t$country\t$kind\talloc ${median(measured.map(_._1)) / 1e6}%.1f MB\twall ${median(measured.map(_._2)) / 1e6}%.0f ms\t(medians of $ticks ticks)")
    tick(n => families.noteFiled(FamilyAnswerStore.questionId(VoterFamily.values.head, s"warm|$n")))   // warm-up
    report("quiet", tick(n => families.noteFiled(FamilyAnswerStore.questionId(VoterFamily.values.head, s"cost|$n"))))
    val before = (live.reached.get, live.missed.get)
    report("search filed", tick(n => feed.publish(TmdbStore.keyOf(TmdbKind.Query, TmdbStore.titleSearchId(country.language.toLanguageTag, s"search filing cost $n")))))
    val after = (live.reached.get, live.missed.get)
    println(s"shadow\t$country\treached ${after._1 - before._1}\tmissed ${after._2 - before._2}\tindex ${live.reads.keys} documents")
  }
}

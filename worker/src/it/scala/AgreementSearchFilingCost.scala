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
 * kept verdicts and family answers; the live stage as the worker builds it -- budgeted, its TMDB searches asked into its
 * index of what each read ([[services.identity.agreement.SearchFilings]]) -- applied until its backlog is read. Then
 * what that first apply (its settling, every apply until the backlog is read) allocated, a total and a cluster's share; then
 * `--ticks` ticks of each kind, each handing three decisions over as new objects (a re-scrape's), medians of allocation
 * (this thread) and wall time:
 *  - `quiet`: the version moved by a family answer filed that no verdict reads;
 *  - `search filed`: a TMDB search filed that no verdict reads -- before stage 2's switch every kept receipt's searches
 *    were read again (the shared id; DE 260 MB, 240 ms on 2026-12-03), now it is filed by its own id, which no receipt
 *    names (DE 90 MB: what a quiet tick costs; docs/design/search-filing-ids.md, "Measured after stage 2").
 * Prints the size of the index. Nothing is written anywhere: the mirror is read through a layer that keeps every write in
 * memory.
 *
 *   scripts/sbt-warm "worker/IntegrationTest/runMain integration.AgreementSearchFilingCost --country de [--ticks 30]"
 */
object AgreementSearchFilingCost {

  val commandLine: CommandLine = CommandLine("AgreementSearchFilingCost", "Measures what a TMDB search filed costs the agreement stage's tick.",
    CommandLine.Value("country", "cc", "the mirror's country (required)"), CommandLine.Value("ticks", "n", "ticks of each kind", default = Some("30")))

  def main(args: Array[String]): Unit = {
    val parsed  = commandLine.parseOrExit(args)
    val code    = parsed.required("country")
    val ticks   = parsed.requiredInt("ticks")
    val country = Country.all.find(_.code == code).getOrElse(sys.error(s"no country $code"))
    val client  = MongoClient("mongodb://127.0.0.1:28017/?directConnection=true")
    // the program's one wall clock: the mirror's moment it measures
    val clock   = java.time.Clock.systemUTC()
    try measure(client, country, ticks, clock) finally client.close()
  }

  private def measure(client: MongoClient, country: Country, ticks: Int, clock: java.time.Clock): Unit = {
    val db       = client.getDatabase(settings.MongoMirror.databaseFor(country.mongoDb))
    val world    = MirrorWorld.at(db, country, clock.instant(), TitleNormalizer.forCountry(country))
    val live     = new LiveAgreementStage(db, country, world)
    println(f"[$country] ${world.listings.size} listings, ${live.resolution.decisions.size} decisions resolved in ${live.resolvedSeconds}%.0f s")
    val settling = tools.Stopwatch.start()
    val (applies, settleBytes) = tools.costs.AllocationMeter.of(live.settled())
    println(f"[$country] settled in $applies applies, ${settling.seconds}%.0f s: ${live.verdicts.all().size} verdicts kept, ${live.reads.keys} documents in the search index")
    // the first apply: every kept verdict read again, every cluster not kept decided afresh
    println(f"cost\t$country\tfirst apply\talloc ${settleBytes / 1e6}%.1f MB\t${settleBytes / 1e3 / live.resolution.decisions.size.max(1)}%.1f KB a cluster\t($applies applies)")
    val (resolution, stage, families, feed, byKey) = (live.resolution, live.stage, live.families, live.feed, live.byKey)

    // a re-scrape's three decisions handed over as new objects each tick, round the unmatched ones
    val unmatched = resolution.decisions.indices.filter(i => resolution.decisions(i).film.isEmpty)
    var turn      = 0
    def handedOver(): Resolution = {
      val picked = (0 until 3).map(k => unmatched((turn * 3 + k) % unmatched.size)).toSet
      turn += 1
      resolution.copy(decisions = resolution.decisions.zipWithIndex.map { case (d, i) => if picked(i) then d.copy()(d.trace) else d })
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
    report("search filed", tick(n => feed.publish(TmdbStore.keyOf(TmdbKind.Query, TmdbStore.titleSearchId(country.language.toLanguageTag, s"search filing cost $n")))))
    println(s"index\t$country\t${live.reads.keys} documents")
    // each read held keeps its filing id once made (Dependency.filing): the heap that costs is bounded by their count
    println(s"receipts\t$country\t${live.verdicts.all().iterator.map(_.reads.size).sum} reads held, ${live.verdicts.all().iterator.flatMap(_.reads.keysIterator).map(_.filing.length).sum} chars of filing ids")
  }
}

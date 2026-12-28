package tools

import models.{ArchivedScrape, Country}

/**
 * The identity program's PHASE-1 GATE (docs/design/identity-resolver.md, "Phase 1"): what
 * fraction of the resolver's query set the recorded answers can serve, per corpus.
 *
 * The query set is [[IdentityLookupSweep]]'s — the identity resolver's own: every listing's detail
 * page, every candidate search and filmography, and every candidate's identity record, a function
 * of the listing set alone — and it is the same
 * set a recording leg run with `KINOWO_IDENTITY_LOOKUPS=true` records, so a gap reported here
 * is exactly what that recording fills.
 *
 * A logical lookup is ANSWERABLE when every HTTP request it made was served by the recording (a
 * remembered 404 counts: it is the service's answer). One unserved request makes the whole
 * lookup unanswerable, because the replay then answers it with something the service never
 * said. The gate is met at 100% on every corpus.
 */
object IdentityQueryCoverage {

  /** One HTTP request, under both names the recordings file it by, and whether what came back
   *  was a failed READ (a timeout, a 5xx, a 403, a 429 — remembered or not) rather than an answer
   *  about the request. */
  final case class Request(query: String, fixtureKey: String, host: String, failedRead: Boolean = false)

  final case class Coverage(label: String, lookups: Int, answerableLookups: Int, requests: Int, answeredRequests: Int,
                            gaps: Seq[Request], served: Seq[Request]) {
    /** Served, but only by a remembered failed read: replayable, and no evidence. */
    def failedReads: Seq[Request] = served.filter(_.failedRead)

    def lookupShare: Double  = if lookups == 0 then 1.0 else answerableLookups.toDouble / lookups
    def requestShare: Double = if requests == 0 then 1.0 else answeredRequests.toDouble / requests
    def met: Boolean         = gaps.isEmpty

    def gapsByHost: Seq[(String, Int)] = gaps.groupBy(_.host).view.mapValues(_.size).toSeq.sortBy { case (h, n) => (-n, h) }

    def line: String = {
      def pct(share: Double) = String.format(java.util.Locale.ROOT, "%.2f%%", share * 100)
      def n(count: Int)      = String.format(java.util.Locale.ROOT, "%,d", count)
      def byHost(rs: Seq[Request]) =
        rs.groupBy(_.host).view.mapValues(_.size).toSeq.sortBy { case (h, c) => (-c, h) }.map { case (h, c) => s"$h $c" }.mkString(", ")
      f"$label%-8s lookups ${n(answerableLookups)}/${n(lookups)} answerable (${pct(lookupShare)}), " +
        s"requests ${n(answeredRequests)}/${n(requests)} served (${pct(requestShare)}" +
        (if failedReads.isEmpty then ")" else s", ${failedReads.size} of them by a remembered failed read: ${byHost(failedReads)})") +
        (if met then " — GATE MET" else s" — ${gaps.size} gap(s): ${byHost(gaps)}; e.g. " + gaps.take(3).map(_.query).mkString(" | "))
    }
  }

  /** Coverage from the requests each lookup made (distinct requests, the order the sweep issued
   *  them) and which requests the recording could not serve. */
  def of(label: String, byLookup: Seq[(String, Seq[Request])], missed: Request => Boolean): Coverage = {
    val requests = byLookup.flatMap(_._2).distinctBy(_.query)
    val gaps     = requests.filter(missed)
    val gapKeys  = gaps.map(_.query).toSet
    Coverage(label, byLookup.size, byLookup.count(_._2.forall(r => !gapKeys(r.query))),
      requests.size, requests.size - gaps.size, gaps, requests.filterNot(missed))
  }

  /** One journalled request, as the coverage files it. */
  def request(entry: RequestJournal.Entry): Request = {
    val query = LookupQuery.of(entry.method, entry.url, entry.body)
    Request(query.key, clients.tools.FixtureTree.fixtureKey(entry.url, entry.body, foldYear = false), query.host,
      failedRead = entry.failure.exists(e => !CachedResponse.failureOf(e, entry.method).definitive))
  }

  /** The requests `journal` writes down, filed under the lookup running when each was made. */
  final class LookupRequests(journal: RequestJournal) {
    private val finished = new java.util.concurrent.ConcurrentLinkedQueue[(String, Seq[Request])]()

    /** Close the running lookup: every request since the last cut is its. */
    def cut(lookup: String): Unit = { finished.add(lookup -> journal.drain().map(request)); () }
    def byLookup: Seq[(String, Seq[Request])] = { import scala.jdk.CollectionConverters.*; finished.asScala.toSeq }
  }

  /** Run the resolver's query set over `rows` against `fetch` — the recording under test — and
   *  measure it. `missed` is asked AFTER the sweep, so a recording that learns its gaps as it
   *  goes reports all of them. */
  def measure(label: String, country: Country, storage: ConvergenceStorage, rows: Seq[ArchivedScrape],
              fetch: HttpFetch, missed: () => Request => Boolean): (Coverage, IdentityLookupSweep.Summary) = {
    val journal = new RequestJournal(fetch)
    val lookups = new LookupRequests(journal)
    val wiring  = FetchReplayWiring(country, storage, rows, journal)
    val summary = IdentityLookupSweep.over(wiring, lookups.cut)
    (of(label, lookups.byLookup, missed()), summary)
  }
}

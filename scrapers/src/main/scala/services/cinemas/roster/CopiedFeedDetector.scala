package services.cinemas.roster

import scala.collection.mutable
import scala.util.hashing.MurmurHash3

import io.prometheus.metrics.core.metrics.Gauge
import io.prometheus.metrics.model.registry.PrometheusRegistry
import models.{ArchivedScrape, Cinema, CinemaMovie, Country}
import play.api.Logging
import services.scrapes.ScrapeArchiveRepository

/**
 * Roster venues whose scraped feed is ANOTHER venue's: an aggregator filing one venue's
 * programme under a second venue's name (Flicks gave the Syracuse IN Pickwick the Park Ridge IL
 * one's, 216 of 216 showtimes, booked through Park Ridge's own Veezi sessions), or one screen
 * wired to two roster names.
 *
 * Told by BOOKING SESSIONS, not by programme: a booking link names one venue's one session, so
 * two venues listing the same sessions list one feed — where two venues showing the same films at
 * the same times are, far more often, a chain running one grid (Cineworld, Odeon), each booking
 * through its own site. Each venue listing is reduced to one fingerprint, the smallest hash among
 * its sessions (a MinHash: two listings with the same sessions have the same fingerprint, and
 * chain-mates' own sessions give them different ones), so the whole roster costs one entry per
 * listing — ~108k on the US, a few MB — instead of one per showtime.
 *
 * Only for the venues whose scraper reads an upstream KNOWN to do this ([[KnownToCopy]], by client):
 * both venues of a copied pair are read through it, so the rest of the roster is neither checked
 * nor indexed, and a country with none of them runs no detector at all.
 *
 * Checked as each venue's scrape lands ([[CopiedFeedArchive]]), and seeded once per boot from the
 * archive's latest scrape of every venue ([[seed]]), so a copy that predates the restart is found
 * again. Until 2026-09-30 this was `DuplicateVenueCensus`: every venue's whole programme compared
 * every 5 minutes, off a scan decoding every showtime — about a quarter of a core on the US worker
 * for a condition that changes only when a venue is scraped. What the census saw and this cannot:
 * a screen listed twice through sources with no booking links at all.
 */
final class CopiedFeedDetector(pairs: Gauge, country: Country, watched: Set[Cinema],
                               threadPools: tools.ThreadPools) extends tools.Stoppable with Logging {
  import CopiedFeedDetector.*

  private val countryCode = country.code
  // Every venue whose latest scrape holds a fingerprint — the original and its copy both, so a copy
  // scraped clean leaves the original's sessions indexed for the next venue that copies them.
  private val owners      = mutable.LongMap.empty[List[Cinema]]
  private val held        = mutable.HashMap.empty[Cinema, Array[Long]]
  // Each venue's latest scrape: the venues whose sessions it lists. A pair lasts until the venue
  // that lists the other's sessions is scraped clean.
  private val copying     = mutable.HashMap.empty[Cinema, Set[Cinema]]
  // The one writer of the three maps above, the seeded flag (and the gauge): landings and the seed take turns, none holds a lock.
  private val landings = new tools.concurrent.SerialRunner
  private var seeded   = false   // read and written only inside `landings`, like the maps

  /** A venue's scrape landed with `films`: its listings now. */
  def venueScraped(cinema: Cinema, films: Seq[CinemaMovie]): Unit = if watched(cinema) then {
    // Fingerprinted before the lock: it reads only `films`, and a scrape walk lands eight venues at
    // once — under the lock it was a quarter of each landing thread's time, one venue after another.
    val fingerprints = fingerprintsOf(films)
    landings.run(land(cinema, fingerprints))
  }

  /** Every venue's latest archived scrape, as it stands — each a landing, but never over a venue a
   *  fresher scrape already landed for since boot. Publishes the gauge from here on. */
  def seed(scrapes: Seq[ArchivedScrape]): Unit = landings.run {
    scrapes.foreach(scrape => if watched(scrape.cinema) && !held.contains(scrape.cinema) then
      scrape.lastSuccess.foreach(s => land(scrape.cinema, fingerprintsOf(s.films))))
  }

  /** The archive has been read whole: from now on the gauge says what the roster holds. */
  def seedComplete(): Unit = landings.run { seeded = true; publish() }

  /** [[seed]] from every venue's latest archived scrape, a page at a time, [[seedComplete]] once the
   *  archive was read whole. A partial read publishes nothing: a copy it missed would read as none. */
  def seedFrom(archive: ScrapeArchiveRepository): Unit =
    if archive.scan(seed).isComplete then seedComplete()
    else logger.warn(s"copied feed ($countryCode): the scrape archive could not be read whole — the gauge stays " +
      "unpublished until the next boot's seed; landings are still checked.")

  /** Seed after `delay` on a scheduler of its own (saying first any [[DistinctVenuePairs]] name on no roster), built through `threadPools` (so the root shuts it): past a boot's heavy
   *  stretch, which it would only slow. A [[stop]] before `delay` cancels the seed, so it never reads a closed archive. */
  def start(archive: ScrapeArchiveRepository, delay: scala.concurrent.duration.FiniteDuration): Unit = {
    sayUnresolved(DistinctVenuePairs.unresolved)
    val scheduler = threadPools.scheduler(s"copied-feed-seed-$countryCode")
    seeding.set(Some(scheduler))
    scheduler.schedule((() => tools.ScheduledTick.logged(s"copied feed ($countryCode) seed", logger)(seedFrom(archive))): Runnable, delay.toSeconds,
      java.util.concurrent.TimeUnit.SECONDS)
    ()
  }

  /** ERROR for names on no roster: the roster was regenerated under a pair the maintainers named, and one of them must update it. */
  def sayUnresolved(names: Seq[String]): Unit = DistinctVenuePairs.unresolvedNote(names).foreach(note => logger.error(note))

  private val seeding = new java.util.concurrent.atomic.AtomicReference[Option[java.util.concurrent.ScheduledExecutorService]](None)

  /** Cancel a seed not yet run, interrupt one running, and wait for it to end. */
  override def stop(): Unit = seeding.getAndSet(None).foreach { scheduler =>
    scheduler.shutdownNow()
    scheduler.awaitTermination(StopWaitMillis, java.util.concurrent.TimeUnit.MILLISECONDS)
    ()
  }

  /** How many distinct session fingerprints the index holds: one per listing of every venue's latest scrape, none left over from an earlier one. */
  private[roster] def indexedListings: Int = landings.run(owners.size)

  /** The pairs whose one venue lists the other's sessions, each once. */
  def copiedPairs: Set[(String, String)] = landings.run(pairsNow)

  private def land(cinema: Cinema, fingerprints: Array[Long]): Unit = {
    val shared       = fingerprints.iterator.flatMap(owners.get).flatMap(_.iterator).filter(_ != cinema)
      .toSeq.groupMapReduce(identity)(_ => 1)(_ + _)
    val copied = shared.collect {
      case (other, n) if n >= MinListings && n >= MinShare * fingerprints.length && !DistinctVenuePairs.contains(cinema, other) => other
    }.toSet
    hold(cinema, fingerprints)
    val before = copying.getOrElse(cinema, Set.empty)
    copying(cinema) = copied
    (copied -- before).foreach(other => logger.warn(s"copied feed ($countryCode): '${cinema.displayName}' lists " +
      s"${shared(other)} of its ${fingerprints.length} listings through '${other.displayName}'s own booking sessions — " +
      "one venue's feed under another's name? Check both in CinemaScraperCatalog; two venues genuinely sharing " +
      "sessions go on DistinctVenuePairs."))
    (before -- copied).foreach(other => logger.info(s"copied feed ($countryCode): '${cinema.displayName}' no longer " +
      s"lists '${other.displayName}'s sessions."))
    publish()
  }

  /** `cinema`'s listings indexed by `fingerprints` in place of the ones it held before. */
  private def hold(cinema: Cinema, fingerprints: Array[Long]): Unit = {
    held.remove(cinema).foreach(_.foreach { fp =>
      owners.get(fp).map(_.filterNot(_ == cinema)).foreach(rest => if rest.isEmpty then { val _ = owners.remove(fp) } else owners.update(fp, rest))
    })
    fingerprints.foreach(fp => owners.update(fp, cinema :: owners.getOrElse(fp, Nil)))
    held.update(cinema, fingerprints)
  }

  private def pairsNow: Set[(String, String)] =
    copying.iterator.flatMap { case (a, others) => others.iterator.map(b =>
      (Ordering.String.min(a.displayName, b.displayName), Ordering.String.max(a.displayName, b.displayName))) }.toSet

  private def publish(): Unit = if seeded then { pairs.labelValues(countryCode).set(pairsNow.size.toDouble); () }
}

object CopiedFeedDetector {
  private val StopWaitMillis = 5000L
  val Name = "kinowo_worker_copied_feed_pairs"

  /** The scraper clients whose upstream has filed one venue's feed under another's name — each
   *  entry names the cases that put it here, all found by the programme census's first prod run
   *  (2026-09-23) and each booking the other venue's very sessions:
   *   - Flicks: the Syracuse IN Pickwick listed the Park Ridge IL one's 216 showtimes, through Park
   *     Ridge's Veezi sessions;
   *   - a bilety24 organiser page: Koło's Kino nad Wartą repeated Konin's, and Braniewo's Baszta
   *     Środa Wielkopolska's Baszta — one organiser page read for two venues.
   *  Everything else that census found (2026-09-23..30) was chain-mates running one grid. */
  val KnownToCopy: Set[String] = Set(
    classOf[services.cinemas.common.FlicksClient].getSimpleName,
    classOf[services.cinemas.pl.Bilety24OrganizerClient].getSimpleName)

  /** The venues among `scrapers` read through a client [[KnownToCopy]]. */
  def watchedVenues(scrapers: Seq[services.cinemas.common.CinemaScraper]): Set[Cinema] =
    scrapers.filter(s => KnownToCopy(s.clientName)).map(_.cinema).toSet

  /** How long after boot the seed reads the archive: past the take-up that settles a US boot. */
  val SeedDelay: scala.concurrent.duration.FiniteDuration = scala.concurrent.duration.Duration(10, "minutes")

  /** A listing counts only with this many distinct booking sessions: one generic link a venue
   *  prints on every showtime (a film page, a box-office home) is shared by every venue using it. */
  val MinSessions: Int = 3

  /** A pair counts when the venue lists at least this many of its listings, and this share of
   *  them, through the other's sessions — one shared listing can be a cross-listed event. */
  val MinListings: Int  = 3
  val MinShare: Double  = 0.5

  def gauge(registry: PrometheusRegistry): Gauge =
    Gauge.builder()
      .name(Name)
      .help("Pairs of roster venues where one venue's latest scrape lists the other's own booking sessions — one venue's feed under another's name (an aggregator mis-filing a feed, or one screen wired to two roster names). Checked as each venue's scrape lands, seeded from the scrape archive at boot; absent until that seed completes. Pairs on DistinctVenuePairs are cleared. Zero is healthy; the worker's WARN line \"copied feed (<country>)\" names the pair. Alerted by DuplicateVenueListing.")
      .labelNames("country")
      .register(registry)

  /** Each listing's fingerprint — the smallest hash among its distinct booking sessions — for the
   *  listings with at least [[MinSessions]] of them.
   *
   *  Every venue landing fingerprints every showtime it lists (a US scrape walk: 4,462 venues, every
   *  few hours), so each session is hashed where it lies in its link — no substring, no set of
   *  strings, both halves of the hash in one pass — and a listing's sessions told apart by hash: two
   *  sessions are one only if their 64-bit hashes agree. */
  private[roster] def fingerprintsOf(films: Seq[CinemaMovie]): Array[Long] = {
    val fingerprints = Array.newBuilder[Long]
    val sessions     = new SessionHashes
    films.foreach(film => if sessions.read(film) then fingerprints += sessions.lowest)
    fingerprints.result().distinct
  }

  /** One film's session hashes at a time, in one buffer reused across a scrape's films. */
  private final class SessionHashes {
    private var hashes = new Array[Long](32)
    private var n      = 0

    /** Reads `film`'s sessions: whether they make a fingerprint, [[MinSessions]] distinct ones. */
    def read(film: CinemaMovie): Boolean = {
      n = 0
      film.showtimes.foreach(_.bookingUrl.foreach(add))
      n >= MinSessions && { java.util.Arrays.sort(hashes, 0, n); distinctSorted >= MinSessions }
    }

    /** The fingerprint [[read]] made: the lowest session hash. */
    def lowest: Long = hashes(0)

    private def add(url: String): Unit = {
      if n == hashes.length then hashes = java.util.Arrays.copyOf(hashes, n * 2)
      hashes(n) = sessionHash(url)
      n += 1
    }

    private def distinctSorted: Int = {
      var distinct = 1
      var i = 1
      while i < n do { if hashes(i) != hashes(i - 1) then distinct += 1; i += 1 }
      distinct
    }
  }

  /** The part of a booking link naming the venue and the session: the host less the labels between
   *  its FIRST label and its domain, then its path and query.
   *   - The first label is where a backend giving each venue its own subdomain names the venue —
   *     admit-one's `reelquinton.` and `reelborehamwood.admit-one.co.uk` both sold
   *     `/?p=seats&perfCode=20303`, each venue numbering its sessions on its own counter, which with
   *     the whole host dropped read as one venue listing the other's feed (2026-10-08..10).
   *   - The domain is where two venues running one ticketing product each on its OWN site differ:
   *     `www.` or `tickets.` and the product's path are all they share, and with only the first
   *     label kept (2026-10-12) their own session counters read as one feed.
   *   - What lies between is dropped: one backend serves one session from regional mirrors —
   *     Veezi's `ticketing.us.` and `ticketing.useast.veezi.com`, through which the Syracuse
   *     Pickwick listed the Park Ridge one's sessions (2026-09-23).
   *  The domain is its name — the rightmost label longer than three characters — and every label
   *  after it (`.co.uk`, `.com`); where that name is the first label, the host stays whole. */
  private[roster] def sessionOf(url: String): String = {
    val (labelStart, labelEnd, restStart) = sessionParts(url)
    url.substring(labelStart, labelEnd) + url.substring(restStart)
  }

  /** [[sessionOf]] as two spans of `url`: [labelStart, labelEnd), the host's first label and its dot, then
   *  everything from restStart — the domain's name after ITS dot, its path and query. A host with no dot is the
   *  first span alone up to its path; a link with no scheme is all path. */
  private def sessionParts(url: String): (Int, Int, Int) = url.indexOf("://") match {
    case -1 => (0, 0, 0)
    case i  =>
      val host     = i + 3
      val path     = pathStart(url, host)
      val firstDot = dotFrom(url, host, path)
      if firstDot < path then (host, firstDot + 1, domainDot(url, firstDot, path) + 1) else (host, path, path)
  }

  /** The first `.` in `url` from `from` up to `until`, or `until` when there is none. */
  @scala.annotation.tailrec
  private def dotFrom(url: String, from: Int, until: Int): Int =
    if from < until && url.charAt(from) != '.' then dotFrom(url, from + 1, until) else from

  /** Where the host starting at `host` ends: its path or query, or the end of `url`. */
  private def pathStart(url: String, host: Int): Int = {
    var path = host
    while path < url.length && url.charAt(path) != '/' && url.charAt(path) != '?' do path += 1
    path
  }

  /** The dot before the host's domain: the one before its rightmost label longer than three letters, past the first label
   *  (what follows is the domain and its `.co.uk`); `firstDot` itself when the host has no label between its first and its domain. */
  private def domainDot(url: String, firstDot: Int, path: Int): Int = {
    var domain = firstDot
    var dot    = firstDot
    while dot != path do {
      val next = dotFrom(url, dot + 1, path)
      if next - dot - 1 > 3 then domain = dot
      dot = next
    }
    domain
  }

  /** `hash64(sessionOf(url))`: two MurmurHash3 string hashes of the session, read in place. */
  private[roster] def sessionHash(url: String): Long = {
    val (labelStart, labelEnd, restStart) = sessionParts(url)
    val labelLength = labelEnd - labelStart
    val length      = labelLength + url.length - restStart
    def at(k: Int): Int = if k < labelLength then url.charAt(labelStart + k) else url.charAt(restStart + k - labelLength)
    var high   = HighSeed
    var low    = LowSeed
    var k      = 0
    while k + 1 < length do {
      val data = (at(k) << 16) + at(k + 1)
      high = MurmurHash3.mix(high, data)
      low  = MurmurHash3.mix(low, data)
      k += 2
    }
    if k < length then { high = MurmurHash3.mixLast(high, at(k)); low = MurmurHash3.mixLast(low, at(k)) }
    (MurmurHash3.finalizeHash(high, length).toLong << 32) | (MurmurHash3.finalizeHash(low, length) & 0xffffffffL)
  }

  private val HighSeed = 0x9747b28c
  private val LowSeed  = 0x5bd1e995
}

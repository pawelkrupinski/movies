package services.lookupfill

import scala.util.Using
import java.util.concurrent.{ConcurrentHashMap, ExecutorService}
import java.util.concurrent.atomic.{AtomicBoolean, AtomicInteger, AtomicIntegerArray, AtomicReference}

import scala.jdk.CollectionConverters.*

import scala.concurrent.duration.*
import scala.util.control.NonFatal

import clients.TmdbClient
import play.api.Logging
import services.identity.vocabulary.{AnswersChanged, Question}
import settings.IdentityLookupFillRate
import tools.{ForwardingHttpFetch, HttpFailureKind, HttpFailureKinds, HttpFetch, ReplyTap}

/** One fill round's live asks: at most `allowance`, each but the first on its own turn of the round's pace (`turns`),
 *  and none to a host after it overloaded. `deferred` counts the gaps it had no budget left for. Single-threaded by
 *  construction (a round is one question walk on one thread); the counters are atomic for the metrics
 *  reader. Closed with its round: its turns end with it. */
final class LookupFillBudget(allowance: Int, turns: tools.Turns) extends AutoCloseable {
  /** The round is over: no more turns of its pace. */
  def close(): Unit = turns.close()

  // The round asks on one thread and its readers (metrics) read from others: every field is a concurrent value, no lock.
  private val used       = new AtomicInteger()
  private val overloaded = ConcurrentHashMap.newKeySet[String]()
  // Each host's DISTINCT requests: one asked again (a title's IMDb suggestions, read both as the films IMDb suggests
  // and as those it lists under the title) is one question, deferred or not.
  private val wanted     = new ConcurrentHashMap[String, java.util.Set[String]]()
  val asked    = new AtomicInteger()
  val answered = new AtomicInteger()
  /** How many more asks this round's allowance has room for. */
  def remaining: Int = allowance - used.get
  /** Asks whose read FAILED — taught nothing (a 5xx, a timeout, a 429, an open breaker); not a 404. */
  val failed   = new AtomicInteger()
  val deferred = new AtomicInteger()
  // each host's reads this round: answered, failed, deferred
  private val byHost = new ConcurrentHashMap[String, AtomicIntegerArray]()
  private val failure = new AtomicReference[Option[LookupFillBudget.Failure]](None)
  private def count(host: String, outcome: Int): Unit = { val _ = byHost.computeIfAbsent(host, _ => new AtomicIntegerArray(3)).incrementAndGet(outcome) }

  /** A read of `host` answered — a 404/410 too: the host's answer. */
  def answeredBy(host: String): Unit = { answered.incrementAndGet(); count(host, 0) }
  /** A read of `host` failed with `e`. */
  def failedAt(host: String, e: Throwable): Unit = { failed.incrementAndGet(); count(host, 1); failure.set(Some(LookupFillBudget.Failure(e, host))) }
  /** The round's latest failed read, and the host it was asked of: what names the host a failed question's read went to. */
  def lastFailure: Option[LookupFillBudget.Failure] = failure.get
  /** How each host's wanted reads came out this round: (answered, failed, deferred). */
  def hosts: Map[String, (Int, Int, Int)] = byHost.asScala.map { (host, c) => host -> (c.get(0), c.get(1), c.get(2)) }.toMap

  /** A slot for one live ask of `url` at `host`, on its turn of the pace; false once the allowance is spent or
   *  the host has overloaded this round. The slot is taken atomically, the turn waited for after it. */
  def acquire(host: String, url: String): Boolean = {
    wanted.computeIfAbsent(host, _ => ConcurrentHashMap.newKeySet[String]()).add(url)
    val before = if overloaded.contains(host) then allowance else used.getAndUpdate(n => if n >= allowance then n else n + 1)
    if before >= allowance then { deferred.incrementAndGet(); count(host, 2); false }
    else { asked.incrementAndGet(); if before > 0 then turns.await(); true }
  }

  /** `host` said stop (429, 5xx, a timeout, an open breaker): no more asks to it this round. The
   *  other hosts' questions go on — one venue page timing out says nothing about TMDB. */
  def backOff(host: String): Unit = { overloaded.add(host); () }
  def backedOff: Boolean = !overloaded.isEmpty
  def overloadedHosts: Set[String] = overloaded.asScala.toSet

  /** Did a host that overloaded carry most of the round's questions (asked or deferred) — the
   *  service the rate paces? Then the next round runs slower; a minor host's overload is answered
   *  by skipping it, and by the pipeline chain's own per-host gate and breaker. */
  def paceOverloaded: Boolean = {
    val sizes = wanted.asScala.view.mapValues(_.size).toMap
    overloaded.asScala.exists(h => sizes.getOrElse(h, 0) * 2 >= sizes.values.sum)
  }
}

object LookupFillBudget {
  /** A read that failed with `failure`, asked of `host`. */
  final case class Failure(failure: Throwable, host: String)
}

/** The fill's LIVE side: every request through `fetch` (the pipeline's shared lookup chain — its
 *  429 gate, breaker and meters — normalized into the model's TMDB store, the only place its answer
 *  goes), each taking one slot of the round's `budget`. Without a slot it is deferred: a
 *  [[LookupGap]], as unanswered as before. An overload ends the round's asks. */
final class LookupFillLiveFetch(fetch: HttpFetch, budget: LookupFillBudget) extends ForwardingHttpFetch with Logging {

  protected def next(url: String): HttpFetch = fetch
  protected def around[A](url: String)(call: HttpFetch => A): A = {
    val host = LookupFillLiveFetch.hostOf(url)
    if !budget.acquire(host, url) then throw new LookupGap(s"deferred: ${tools.RedactedUrl(url)}")
    else try { val a = call(fetch); budget.answeredBy(host); a }
    catch {
      // The one classifier: a 404/410 is TMDB's answer ("nothing here"); everything else taught nothing.
      case absent if tools.ReadOutcome.isAbsent(absent) =>
        budget.answeredBy(host); throw absent
      case NonFatal(e) => failedAt(host, e); throw e
    }
  }

  /** A read of `host` that taught nothing (`e`), counted -- and an overload backed off: no more asks to it this round. */
  private def failedAt(host: String, e: Throwable): Unit = {
    budget.failedAt(host, e)
    val overload = LookupFillLiveFetch.isOverload(e)
    // The host only: a URL may carry a key.
    logger.info(s"identity lookup fill: $host failed (${e.getClass.getSimpleName}${if overload then ", overload" else ""})")
    if overload then budget.backOff(host)
  }
}

object LookupFillLiveFetch {
  /** Lower-cased, as the host breakers and the question memory name it. */
  def hostOf(url: String): String =
    tools.UrlHost.of(url).getOrElse(url.takeWhile(_ != '?').toLowerCase(java.util.Locale.ROOT))

  /** The service asking us to slow down, or not answering ([[tools.HttpFailureKinds]]): a rate limit, any 5xx, an open
   *  breaker, a network-level failure. Not a replayed fixture's miss (the network never throws it): permanent, as
   *  `RetryingHttpFetch` reads it. */
  def isOverload(e: Throwable): Boolean = HttpFailureKinds.of(e) match {
    case HttpFailureKind.RateLimited(_, _) | HttpFailureKind.Overloaded(_) | HttpFailureKind.ServerError(_) => true
    case HttpFailureKind.CircuitOpen | HttpFailureKind.TimedOut | HttpFailureKind.ConnectionFailed      => true
    case _                                                                                              => false
  }
}

/** A fill round's lookups, built over its `budget` ([[over]]): every request through `liveFetch` (the pipeline's shared
 *  lookup chain) within that budget ([[LookupFillLiveFetch]]), its answer normalized into the model's TMDB store
 *  (`normalizer`, [[ReplyTap]]), asked by TMDB (`tmdb` over that fetch) and IMDb
 *  ([[TmdbIdentityLookups.live]]). */
final class LookupFillChain(tmdb: HttpFetch => TmdbClient, liveFetch: HttpFetch, normalizer: TmdbNormalizer,
                            turns: FiniteDuration => tools.Turns) {
  /** A round's budget: `allowance` asks, each but the first on a turn of `pace` ([[tools.Turns.scheduled]] on the root's
   *  scheduler; a replay's never wait), closed by the round as it ends. */
  def budget(allowance: Int, pace: FiniteDuration): LookupFillBudget = new LookupFillBudget(allowance, turns(pace))

  /** One round's TMDB client and lookups over `budget`. */
  def over(budget: LookupFillBudget): LookupFillAsker = {
    val fetch  = new ReplyTap(new LookupFillLiveFetch(liveFetch, budget), normalizer)
    val client = tmdb(fetch)
    LookupFillAsker(client, TmdbIdentityLookups.live(client, fetch))
  }
}

/** One fill round's outcome. */
final case class LookupFillRound(asked: Int, answered: Int, failed: Int, deferred: Int, backedOff: Boolean,
                                   rate: IdentityLookupFillRate)

/** Where the fill reports: its last round's asks, answers and deferrals. */
trait LookupFillMetrics {
  def round(r: LookupFillRound): Unit
}

object LookupFillMetrics {
  val noop: LookupFillMetrics = _ => ()
}

/**
 * The PACED LIVE LOOKUP FILL of the identity model (docs/design/identity-resolver.md §19): the model
 * answers only from its normalized TMDB store, and most of the resolver's questions (yearless
 * searches, director walks, candidate records) are ones nothing else asks. Each round takes the
 * model's GAPS (`IncrementalResolver.gaps`: the questions its nodes asked that the store cannot
 * answer, and the records it lacks) — so the questions are exactly the resolver's own
 * (`CandidateQueries`), with no second list — and asks each unanswered TMDB or IMDb suggestion
 * question live, at most `rate` per minute over the round's `window` (the fill's interval, so a
 * round's allowance is what fits before the next), through `chain` (the shared lookup chain:
 * its 429 gate, breaker and pace), filed ONLY into the store, which the model then reads. Which gaps are due, and what
 * each round's asks leave in the question memory, is its `ledger`'s ([[LookupFillLedger]]).
 *
 * Venue details are NOT asked: the pipeline's own detail enrichment reads every listing's page into
 * venue_pages on its own cadence, and the model reads it from there (`VenuePageIndex`).
 *
 * Back-off: an overload (429, 5xx, open breaker, timeout) ends the round at once, and the next
 * round runs at half the rate; each clean round doubles it back, up to the configured rate. One
 * round at a time; a tick that finds one running starts none.
 */
final class LookupFill(
  // What a round asks: the model's gaps, the renewals due and the ledger of which gaps are due.
  wanted:      LookupFill.Wanted,
  chain:       LookupFillChain,
  pacing:      LookupFill.Pacing,
  // Where each round is reported: the metrics, and the `ScheduledTickStale` tick ([[LookupFill.Tick]]) of each round that ran
  // to its end: its schedule ([[LookupFillSchedule]]) only hands a round to `executor`, so a round that hangs or fails every
  // time is seen here or nowhere.
  reporting:   LookupFill.Reporting,
  executor:    ExecutorService,
  clock:       java.time.Clock
) extends Logging {
  // When the last round began: a round's allowance is the rate over the time since, never more than a `window` —
  // rounds run as the model finds gaps (`EventTrigger`), not only once a window, and must not ask more for it.
  private val lastRound = new AtomicReference[Option[java.time.Instant]](None)

  private val running = new AtomicBoolean(false)
  private val current = new AtomicReference[Option[IdentityLookupFillRate]](None)

  /** The rate the next round runs at: the configured one, less any back-off still in force. */
  def effectiveRate: IdentityLookupFillRate = LookupFill.effective(current.get, pacing.rate())

  /** One round at `now`, the unit's one clock read: its gaps, memory, renewals and tick completion all take it. */
  def round(now: java.time.Instant): LookupFillRound = {
    // the configuration and the window, each read once for the round
    val configured = pacing.rate()
    val every      = pacing.window().value
    val at         = LookupFill.effective(current.get, configured)
    val span       = LookupFill.span(lastRound.getAndSet(Some(now)), now, every)
    // Each ask but the first on a turn of the round's pace; the turns end with the round, however it ends.
    Using.resource(chain.budget(at.allowanceOver(span), at.pace)) { budget =>
      // Live within the budget, every answer normalized into the model's TMDB store — where the model's
      // gaps are, by definition, not yet.
      val asker = chain.over(budget)
      // Exactly the questions the identity model found unanswered, and the records it lacks — never
      // a walk of every listing's questions: the model knows its gaps. A record a newly answered
      // search names is the model's gap after its next drain, and the next round's question.
      val outcomes = wanted.ledger.askDue(wanted.ledger.due(wanted.questions(now), now), asker, budget)
      wanted.ledger.remember(outcomes, budget, now)
      renew(asker, budget, now)
      wanted.ledger.roundEnded(budget, now)
      current.set(Some(LookupFill.next(at, configured, budget.paceOverloaded)))
      val r = LookupFillRound(budget.asked.get(), budget.answered.get(), budget.failed.get(), budget.deferred.get(),
        budget.backedOff, at)
      reporting.metrics.round(r)
      reporting.ticks.completed(LookupFill.Tick, every, now)
      logger.info(s"identity lookup fill: asked ${r.asked} (${r.answered} answered, ${r.failed} failed), deferred ${r.deferred} " +
        s"at ${at.perMinute}/min${if r.backedOff then s" — backed off ${budget.overloadedHosts.toSeq.sorted.mkString(", ")}" else ""}")
      r
    }
  }

  /** One round, on the calling thread, at the instant it reads once. */
  def round(): LookupFillRound = round(clock.instant())

  /** With what the allowance has left, the aged questions, records and people asked again ([[QuestionRenewals]]). */
  private def renew(asker: LookupFillAsker, budget: LookupFillBudget, now: java.time.Instant): Unit =
    wanted.renewals(now).iterator.takeWhile(_ => budget.remaining > 0).foreach(asker.askAgain)

  /** Start a round in the background unless one is running. A worker's shutdown interrupts a round
   *  waiting its turn or mid-fetch: that ends it, interrupt re-asserted, rather than escaping `NonFatal` as an
   *  uncaught exception Sentry reports as FATAL on every restart. */
  def start(): Unit =
    if running.compareAndSet(false, true) then
      executor.execute(() => try roundGuarded() finally running.set(false))

  private def roundGuarded(): Unit =
    try { val _ = round(clock.instant()) } catch roundFailure // the round reports itself

  private val roundFailure: PartialFunction[Throwable, Unit] = {
    case _: InterruptedException => Thread.currentThread().interrupt()
    case NonFatal(e)             => logger.error("identity lookup fill: round failed", e)
  }
}

object LookupFill {
  /** What a round asks: the model's `questions` (its unanswered gaps as of an instant), the `renewals` that have aged, and
   *  the `ledger` of which gaps are due and what each round's asks left in the question memory. */
  final case class Wanted(questions: java.time.Instant => AnswersChanged, renewals: java.time.Instant => Seq[Question], ledger: LookupFillLedger)

  /** How fast a round asks: the configured `rate` per minute and the `window` (the fill's interval) its allowance is taken
   *  over, each read once a round (they are the live configuration's). */
  final case class Pacing(rate: () => IdentityLookupFillRate, window: () => settings.IdentityLookupFillInterval)

  /** Where a round is reported: its `metrics`, and the `ticks` recorder its completion is told to. */
  final case class Reporting(metrics: LookupFillMetrics, ticks: tools.TickRecorder)

  /** The fill's tick: armed by its schedule ([[LookupFillSchedule]]), completed by each round that ran to its end. */
  val Tick = "identity-lookup-refresh"

  /** The rate the next round runs at: the `configured` one, less any back-off (`current`) still in force. */
  private[lookupfill] def effective(current: Option[IdentityLookupFillRate], configured: IdentityLookupFillRate): IdentityLookupFillRate =
    current.filter(_.perMinute < configured.perMinute).getOrElse(configured)

  /** The time a round's allowance is over: since the last round began, never more than a `window`. */
  private[lookupfill] def span(last: Option[java.time.Instant], now: java.time.Instant, window: FiniteDuration): FiniteDuration =
    last.fold(window)(was => FiniteDuration(java.time.Duration.between(was, now).toMillis.max(0L),
      java.util.concurrent.TimeUnit.MILLISECONDS).min(window))

  /** The back-off carried to the next round: half the rate after an overload of the paced host, else doubled back up to `configured`. */
  private[lookupfill] def next(at: IdentityLookupFillRate, configured: IdentityLookupFillRate, paceOverloaded: Boolean): IdentityLookupFillRate =
    if paceOverloaded then at.halved else IdentityLookupFillRate((at.perMinute * 2).min(configured.perMinute))

  /** A renewal's read whose failure says nothing: asked again next time. The fetch itself has said it
   *  ([[LookupFillLiveFetch]]'s line), so only a read's own refusal -- the transport's or the host's status -- ends here. */
  private[lookupfill] def quietly[A](read: => A): Unit =
    try { val _ = read } catch { case _: java.io.IOException | _: tools.HttpStatusException => () }

  /** What one asked gap came to in a round. */
  private[services] sealed trait Asked
  private[services] object Asked {
    /** Deferred for want of budget: nothing to remember. */
    case object Settled    extends Asked
    /** Answered: a run of failures it had is over, and counts again from none. */
    case object Answered   extends Asked
    /** TMDB answered and left it unanswered (a 404, nothing the store takes): the day's wait. */
    case object Unanswered extends Asked
    /** A read it took failed (5xx, timeout, 429, open breaker): the short failure backoff. */
    case object Failed     extends Asked
  }
}

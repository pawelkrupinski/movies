package tools

import services.tasks.MeteredTaskQueue
import services.tasks.{TaskPipelineBinder, WorkerTaskMetrics}
import services.MonitoringHttpFetch
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.{MongoCachingDetailFetch, UptimeMonitor}

import services.tasks.{CachingTaskQueue, TaskQueue}

import scala.concurrent.duration._
import scala.jdk.CollectionConverters._

/**
 * A decorator must forward every member its trait gives a DEFAULT body, or say why not.
 *
 * Inheriting the default compiles, runs and answers something plausible — which is how
 * `FallbackHttpFetch` dropped the auth headers of `get(url, headers)` (the default calls
 * `get(url)`), and how a wrapper that forgets `getBytes` round-trips a legacy
 * single-byte page through UTF-8. `DecoratorTransparencySpec` holds the cinema-scraper
 * decorators to this; this holds every other decorated trait: [[HttpFetch]] and
 * [[TaskQueue]] (whose default `watchWaiting` answers "no change stream", silently
 * turning an event-driven worker back into a poller).
 *
 * Decorators and defaulted members are both found by reflection ([[TraitDecorators]]),
 * so a new wrapper or a new default is covered — or fails here until it is.
 */
class DefaultedMemberForwardingSpec extends AnyFlatSpec with Matchers {

  /** A trait, how to build each of its decorators, and the defaults a decorator may
   *  keep — each with the reason it is safe. */
  private final case class Decorated[T](
    `trait`:    Class[T],
    anchors:    Seq[Class[?]],
    factories:  Map[Class[?], T => T],
    mayInherit: Map[(Class[?], String), String]
  )

  private val getAsync = "getAsync(String)"
  private val headerGet = "get(String, Map)"

  private val httpFetch = Decorated[HttpFetch](
    classOf[HttpFetch],
    // One class per classes directory a decorator may live in: http, common, the scrapers, the worker.
    anchors = Seq(classOf[HttpFetch], classOf[PacedHttpFetch], classOf[services.cinemas.CinemaScraperCatalog], classOf[services.lookupfill.LookupFillLiveFetch]),
    factories = Map(
      classOf[PacedHttpFetch]              -> ((d: HttpFetch) => PacedHttpFetch.perProcess(d, intervalFor = _ => None, clock = SpecClock.Pinned, hostWait = HostWait.parked(_ => ()))),
      classOf[ThrottledHttpFetch]          -> ((d: HttpFetch) => new ThrottledHttpFetch(d, clock = SpecClock.Pinned, hostWait = HostWait.parked(_ => ()))),
      classOf[HostCircuitBreakerHttpFetch] -> ((d: HttpFetch) => new HostCircuitBreakerHttpFetch(d, clock = SpecClock.Pinned)),
      classOf[MemoizedHttpFetch]           -> ((d: HttpFetch) => new MemoizedHttpFetch(d)),
      classOf[CachingDetailFetch]          -> ((d: HttpFetch) => new CachingDetailFetch(d)),
      classOf[MongoCachingDetailFetch]     -> ((d: HttpFetch) => new MongoCachingDetailFetch(d, None, 1.hour, services.DetailCacheChain("decorator_probe"), new tools.TtlIndexMismatches, _root_.tools.SpecClock.Pinned)),
      classOf[MonitoringHttpFetch]         -> ((d: HttpFetch) => new MonitoringHttpFetch(d, new UptimeMonitor(clock = _root_.tools.SpecClock.Pinned, sleep = _ => ()))),
      classOf[CountingHttpFetch]           -> ((d: HttpFetch) => new CountingHttpFetch(d, HttpOutcomeRecorder.noop)),
      classOf[HttpTelemetry]               -> ((d: HttpFetch) => new HttpTelemetry(d, new OutcomeCounting(HttpOutcomeRecorder.noop))),
      classOf[StickyShardHttpFetch]        -> ((d: HttpFetch) => new StickyShardHttpFetch(IndexedSeq(d))),
      classOf[FallbackHttpFetch]           -> ((d: HttpFetch) => new FallbackHttpFetch(Seq("only" -> d), _root_.tools.SpecStopwatch.Frozen)),
      classOf[SessionWarmingHttpFetch]     -> ((d: HttpFetch) => new SessionWarmingHttpFetch(d, "https://decorator.test/")),
      // A budget with room: every call reaches the fetch it decorates.
      classOf[services.lookupfill.LookupFillLiveFetch] -> ((d: HttpFetch) =>
        new services.lookupfill.LookupFillLiveFetch(d, new services.lookupfill.LookupFillBudget(Int.MaxValue, Turns.Unpaced(0.seconds)))),
      // Counts the changes sweep's requests against its per-minute allowance.
      classOf[services.lookupfill.TmdbChangesSweep.CountingFetch] -> ((d: HttpFetch) =>
        new services.lookupfill.TmdbChangesSweep.CountingFetch(d)),
      // Counts a live ask's failed reads into its own requests, so a gap whose read failed is asked again on the failure backoff.
      classOf[services.lookupfill.LiveAsks.Counted] -> ((d: HttpFetch) => new services.lookupfill.LiveAsks.Counted(d, new services.lookupfill.LiveAsks.Requests)),
      // Asks a recoverable failure again on the spot.
      classOf[RetryingHttpFetch] -> ((d: HttpFetch) => new RetryingHttpFetch(d, _ => ())),
      // Normalizes what it sees into a store as a side effect; every call reaches the fetch it decorates.
      classOf[services.lookupfill.NormalizingHttpFetch] -> ((d: HttpFetch) =>
        new services.lookupfill.NormalizingHttpFetch(d, new services.lookupfill.TmdbNormalizer(
          new services.tmdb.TmdbStore(new services.tmdb.InMemoryTmdbDocuments, java.time.Clock.fixed(java.time.Instant.EPOCH, java.time.ZoneOffset.UTC)))))
    ),
    mayInherit =
      // The default runs `this.get(url)` on a pool thread — through the decorator's own
      // `get`, so the decoration still applies.
      Seq(classOf[PacedHttpFetch], classOf[ThrottledHttpFetch], classOf[HostCircuitBreakerHttpFetch],
          classOf[MemoizedHttpFetch], classOf[CachingDetailFetch], classOf[MongoCachingDetailFetch],
          classOf[MonitoringHttpFetch], classOf[CountingHttpFetch], classOf[StickyShardHttpFetch],
          classOf[FallbackHttpFetch], classOf[SessionWarmingHttpFetch], classOf[services.lookupfill.LookupFillLiveFetch],
          classOf[services.lookupfill.NormalizingHttpFetch], classOf[services.lookupfill.TmdbChangesSweep.CountingFetch],
          classOf[services.lookupfill.LiveAsks.Counted], classOf[RetryingHttpFetch])
        .map(c => (c: Class[?], getAsync) -> "the default async get goes through the decorator's own get").toMap ++
      Map(
        // The counter is where the hook ends: it records `unexpected_content` itself, and the leaf below counts nothing.
        (classOf[CountingHttpFetch], "noteUnexpectedContent(String, List)") -> "innermost counter: records the outcome itself",
        // Its sink says where the note ends: the outcome counter records `unexpected_content` itself, the leaf below counts nothing.
        (classOf[HttpTelemetry], "noteUnexpectedContent(String, List)") -> "the sink decides: the innermost counter records the outcome itself",
        // It reports the delegate's future on completion: the future it returns is the delegate's, observed.
        (classOf[HttpTelemetry], getAsync) -> "the delegate's own future, observed on completion by the sink",
        // Its legs are routes of one chain, each with its own counter: the reply names the leg that answered
        // (HttpReply.answeredBy) and the note goes to that leg alone.
        (classOf[FallbackHttpFetch], "getReply(String, Map)")             -> "adds the answering leg to the reply",
        (classOf[FallbackHttpFetch], "postReply(String, String, String)") -> "adds the answering leg to the reply",
        (classOf[FallbackHttpFetch], "noteUnexpectedContent(String, List)") -> "goes to the leg the reply names, not to the chain",
        // A detail page does not vary by request header; both caches key on the URL alone.
        (classOf[CachingDetailFetch], headerGet)      -> "detail pages do not vary by header; keyed on the URL",
        (classOf[MongoCachingDetailFetch], headerGet) -> "detail pages do not vary by header; keyed on the URL",
        // Its reply is the remembered body, from the same memory `get` answers from.
        (classOf[CachingDetailFetch], "getReply(String, Map)")      -> "answered from the memory, keyed on the URL",
        (classOf[MongoCachingDetailFetch], "getReply(String, Map)") -> "answered from the memory, keyed on the URL"
      )
  )

  private val taskQueue = Decorated[TaskQueue](
    classOf[TaskQueue],
    anchors = Seq(classOf[TaskQueue], classOf[MeteredTaskQueue]),
    factories = Map(
      classOf[CachingTaskQueue] -> ((d: TaskQueue) => new CachingTaskQueue(d)),
      classOf[MeteredTaskQueue] -> ((d: TaskQueue) => new MeteredTaskQueue(d,
        new TaskPipelineBinder("pl", new WorkerTaskMetrics.Series(poolSize = 1, countryCodes = Seq("pl")).tasks)))
    ),
    mayInherit = Map.empty
  )

  Seq(httpFetch, taskQueue).foreach { case Decorated(t, anchors, factories, mayInherit) =>
    val name = t.getSimpleName

    s"Every $name decorator" should "be listed here, so it is held to the check below" in {
      anchors.flatMap(TraitDecorators.discover(t, _)).toSet shouldBe factories.keySet
    }

    it should "have a default to forward at all (else this spec checks nothing)" in {
      TraitDecorators.defaulted(t) should not be empty
    }

    factories.toSeq.sortBy(_._1.getSimpleName).foreach { case (decoratorClass, decorate) =>
      it should s"forward every defaulted member through ${decoratorClass.getSimpleName}" in {
        val dropped = TraitDecorators.defaulted(t).flatMap { member =>
          val signature = TraitDecorators.signature(member)
          if (mayInherit.contains((decoratorClass, signature))) None
          else {
            // One answer per member, so "the decorator returned the delegate's answer" is
            // an identity, not a lookalike.
            val answers = new java.util.concurrent.ConcurrentHashMap[String, Any]
            val (delegate, calls) = TraitDecorators.recording(t, m =>
              answers.computeIfAbsent(TraitDecorators.signature(m), _ => TraitDecorators.sampleAnswer(m.getReturnType)))
            val args     = member.getParameterTypes.toSeq.map(TraitDecorators.sampleArgument)
            val answered = member.invoke(decorate(delegate), args.map(_.asInstanceOf[AnyRef])*)
            val reached  = calls.asScala.exists(c => c.method == signature && c.args == args)
            val same = (answered, Option(answers.get(signature))) match {
              case (a: Array[Byte], Some(e: Array[Byte])) => a.sameElements(e)
              case (null, None)                           => true // a Unit member
              case (a, Some(e))                           => a == e
              case _                                      => false
            }
            if (reached && same) None
            else Some(s"$signature: delegate ${if (reached) "reached" else "NEVER reached with the same arguments"}, " +
              s"answer ${if (same) "forwarded" else "not the delegate's"} (delegate saw ${calls.asScala.map(_.method).mkString(", ")})")
          }
        }
        withClue(s"${decoratorClass.getSimpleName} inherits $name defaults instead of forwarding them — " +
          s"override each to call the delegate, or list it in `mayInherit` with the reason it is safe:\n") {
          dropped shouldBe empty
        }
      }
    }
  }
}

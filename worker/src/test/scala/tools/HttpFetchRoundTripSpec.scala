package tools

import clients.tools.ScriptedWireHttpFetch
import clients.tools.ScriptedWireHttpFetch.{Refused, Replied}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.nio.charset.StandardCharsets
import java.util.concurrent.ExecutionException

import scala.util.control.NonFatal

/**
 * A recording and its replay agree, for EVERY way a client can ask: the round trip of the HttpFetch contract.
 *
 * The recorder files each answer under a key built from HOW it was asked (a body under GET, raw bytes under BYTES, a
 * POST under its body); the replay asks the same questions again and finds them only if it builds the same keys. A
 * refactor that changes which member a call reaches -- 76ae2d7 sent `getReply` straight to the delegate's `getReply`, so
 * Metacritic's and Rotten Tomatoes' pages and slug 404s were filed under BYTES and asked under GET -- breaks that
 * silently: every unit test of each side passes, and the replay misses hermetically (convergence #2024/#2025, coverage
 * down 80-93% in every country).
 *
 * So each call shape below is asked of the PRODUCTION recording chain ([[ArchiveReplayWiring.recordedChain]] over a
 * scripted wire and a recording cache, as the recorder builds it), then asked again of the PRODUCTION replay chain (the
 * same function over the tree and the verdicts the recording left, and over the [[HermeticHttpLeaf]] a hermetic leg
 * ends in, with the leg's own listing of remembered failures), once as a 200, as a 404 and as a 503. The replay must
 * answer what the recording saw, name no gap for a 200 or a 404, and reach no wire.
 *
 * The COMPLETENESS GUARD reads the contract's members by reflection: a member nothing here asks fails the spec, so a new
 * one adds its case.
 */
class HttpFetchRoundTripSpec extends AnyFlatSpec with Matchers with ScratchDirectories {
  import HttpFetchRoundTripSpec.*

  private val Json    = "application/json"
  private val Headers = Map("x-round-trip" -> "1")

  /** What a call saw, whatever its shape. */
  private sealed trait Seen
  private final case class Answered(body: String, contentType: Option[String] = None, finalUrl: Option[String] = None) extends Seen
  private final case class RawBytes(content: List[Byte])                                                              extends Seen
  private case object Absent                                                                                          extends Seen
  private case object Noted                                                                                           extends Seen
  private final case class Refusal(code: Int)                                                                         extends Seen
  private final case class Failed(error: String)                                                                      extends Seen

  private enum Kind { case Text, Reply, Raw, Maybe, Note, Unsent }

  /** One way to ask: the contract member it reaches (`HttpFetch.signature`) and what it does to a fetch for a url. */
  private final case class Shape(member: String, label: String, kind: Kind, outcomes: List[Outcome], withHeaders: Boolean, ask: (HttpFetch, String) => Seen)

  private def text(body: String): Seen = Answered(body)

  private val shapes: List[Shape] = List(
    Shape("get(String)", "get", Kind.Text, All, false, (f, u) => text(f.get(u))),
    Shape("get(String,Map)", "get with headers", Kind.Text, All, true, (f, u) => text(f.get(u, Headers))),
    Shape("getBytes(String)", "getBytes", Kind.Raw, All, false, (f, u) => RawBytes(f.getBytes(u).toList)),
    Shape("getAsync(String)", "getAsync", Kind.Text, All, false, (f, u) => text(awaited(f.getAsync(u)))),
    Shape("post(String,String,String)", "post", Kind.Text, All, false, (f, u) => text(f.post(u, """{"q":1}""", Json))),
    Shape("post(String,String,String,Map)", "post with headers", Kind.Unsent, All, true, (f, u) => text(f.post(u, """{"q":1}""", Json, Headers))),
    Shape("post(String,String,String,Map)", "post with no headers", Kind.Text, All, false, (f, u) => text(f.post(u, """{"q":2}""", Json, Map.empty))),
    Shape("getReply(String,Map)", "getReply with no headers", Kind.Reply, All, false, (f, u) => replied(f.getReply(u, Map.empty))),
    Shape("getReply(String,Map)", "getReply with headers", Kind.Reply, All, true, (f, u) => replied(f.getReply(u, Headers))),
    Shape("postReply(String,String,String)", "postReply", Kind.Reply, All, false, (f, u) => replied(f.postReply(u, """{"q":3}""", Json))),
    Shape("noteUnexpectedContent(String,List)", "noteUnexpectedContent", Kind.Note, List(Ok), false, (f, u) => { f.noteUnexpectedContent(u, List("tree")); Noted }),
    // The reads the clients make (Metacritic and Rotten Tomatoes read through `HttpRead.page` / `pageOrNone`, the
    // legacy single-byte cinemas through `pageBytes`, the WordPress and GraphQL ones through `postPage`).
    Shape("getReply(String,Map)", "HttpRead.page", Kind.Text, All, false, (f, u) => text(HttpRead.page(f, u))),
    Shape("getReply(String,Map)", "HttpRead.page with headers", Kind.Text, All, true, (f, u) => text(HttpRead.page(f, u, Headers))),
    Shape("getReply(String,Map)", "HttpRead.pageOrNone", Kind.Maybe, All, false, (f, u) => HttpRead.pageOrNone(f, u).fold[Seen](Absent)(text)),
    Shape("getBytes(String)", "HttpRead.pageBytes", Kind.Raw, All, false, (f, u) => RawBytes(HttpRead.pageBytes(f, u).toList)),
    Shape("post(String,String,String,Map)", "HttpRead.postPage", Kind.Text, All, false, (f, u) => text(HttpRead.postPage(f, u, """{"q":4}""")))
  )

  private def replied(reply: HttpReply): Seen = Answered(reply.body, reply.contentType, reply.finalUrl)

  private def awaited(future: java.util.concurrent.CompletableFuture[String]): String =
    try future.get() catch { case e: ExecutionException => throw e.getCause }

  /** One shape asked as one outcome: its own url, so no two cases share a recorded file or a verdict. */
  private final case class Case(shape: Shape, outcome: Outcome, url: String) {
    def name: String = s"${shape.label} answered ${outcome.label}"
    def expectedBody: String = s"<html>${shape.label} ${outcome.label}</html>"

    /** What the wire's script says this call sees. */
    def expected: Seen = (shape.kind, outcome) match {
      case (Kind.Note, _)       => Noted
      // The cache cannot send POST headers and says so (`HttpFetch.post`'s 4-argument default): the chain's composite, every time.
      case (Kind.Unsent, _)     => Failed("AllBackendsFailedException")
      // Every leg failed, and the last leg's 503 is no "not found": the chain throws its composite (`FallbackHttpFetch.allFailed`).
      case (_, Down)            => Failed("AllBackendsFailedException")
      case (Kind.Maybe, Gone)   => Absent
      case (_, Gone)            => Refusal(404)
      case (Kind.Raw, Ok)       => RawBytes(expectedBody.getBytes(StandardCharsets.UTF_8).toList)
      // The wire's content type and final URL do not survive the chain: the verdict cache is a bare `HttpFetch`, whose reply
      // is its body alone. Recording and replay agree, both with none.
      case (Kind.Reply, Ok)     => Answered(expectedBody)
      case (_, Ok)              => Answered(expectedBody)
    }
  }

  private val cases: List[Case] = shapes.zipWithIndex.flatMap { case (shape, index) =>
    shape.outcomes.map(outcome => Case(shape, outcome, s"https://round-trip.test/shape-$index/${outcome.label}"))
  }

  private def scriptOf(cases: List[Case]): Map[String, ScriptedWireHttpFetch.Answer] = cases.map { c =>
    c.url -> (c.outcome match {
      case Ok        => Replied(HttpReply(c.expectedBody, Some("text/html; charset=utf-8"), finalUrl = Some(s"${c.url}/final")))
      case Gone      => Refused(404)
      case Down      => Refused(503)
    })
  }.toMap

  private def seen(call: => Seen): Seen =
    try call
    catch {
      case refused: HttpStatusException => Refusal(refused.code)
      case missing: MissingFixtureException => Failed(s"hermetic miss: ${missing.getMessage}")
      case NonFatal(other)              => Failed(other.getClass.getSimpleName)
    }

  /** The recording: every case asked of the recorder's chain over the scripted wire. */
  private final case class Recording(tree: java.nio.file.Path, store: InMemoryEnrichmentCacheStore, seen: Map[Case, Seen], wire: List[String])

  private lazy val recording: Recording = {
    val tree  = tempDirectory("http-round-trip")
    val store = new InMemoryEnrichmentCacheStore()
    val cache = new EnrichmentCache(store, SpecStopwatch.Frozen, persistSuccesses = false, transients = EnrichmentCache.Transients.Recorded)
    val wire  = new ScriptedWireHttpFetch(scriptOf(cases))
    val chain = ArchiveReplayWiring.recordedChain("tree", settings.FixtureRoot(tree), Some(cache), wire, "tree", "verdicts", keepsExpiredOnFailure = true)
    Recording(tree, store, cases.map(c => c -> seen(c.shape.ask(chain, c.url))).toMap, wire.requests)
  }

  /** The replay: the same cases asked of the replay's chain over what the recording left, with nothing behind it. */
  private final case class Replay(seen: Map[Case, Seen], missing: MissingFixtures)

  private lazy val replay: Replay = {
    val left    = recording
    val cache   = new EnrichmentCache(left.store, SpecStopwatch.Frozen, persistSuccesses = false, transients = EnrichmentCache.Transients.Replayed)
    cache.preload()
    val missing = new MissingFixtures
    val chain   = ArchiveReplayWiring.recordedChain("tree", settings.FixtureRoot(left.tree), Some(cache), new HermeticHttpLeaf(missing), "tree", "verdicts",
      replayedFailure = MissingFixtures.listingPassingFailures(missing))
    Replay(cases.map(c => c -> seen(c.shape.ask(chain, c.url))).toMap, missing)
  }

  private def gapFor(c: Case): Boolean = replay.missing.keys.exists { case (_, request) => request.contains(c.url) }

  // The recording's own answers first: a harness that answered nothing would make every round trip trivially equal.
  "the recording chain" should "answer every case as the wire did" in {
    val wrong = cases.flatMap { c =>
      val expected = c.expected
      Option.when(recording.seen(c) != expected)(s"${c.name}: recorded ${recording.seen(c)}, the wire said $expected")
    }
    wrong shouldBe Nil
  }

  for (c <- cases) {
    "the replay chain" should s"answer ${c.name} as the recording saw it" in {
      val recorded = recording.seen(c)
      val replayed = replay.seen(c)
      replayed shouldBe recorded
      if (c.outcome != Down) withClue(s"${c.name} named a gap: ")(gapFor(c) shouldBe false)
    }
  }

  "the replay chain" should "reach no wire and name no gap for a 200 or a 404" in {
    val wired = replay.missing.keys.filter { case (_, request) => cases.exists(c => c.outcome != Down && request.contains(c.url)) }
    wired shouldBe Nil
  }

  // A 503 is a failure of the moment, remembered by the recording and listed by the replay as a gap the next fill asks
  // again (`MissingFixtures.listingPassingFailures`): by design, so it is answered as the recording saw it AND named (a
  // GET sent with headers is not listed: the fill cannot send them again).
  "the replay chain" should "answer a 503 as the recording saw it and name it as a gap to fill" in {
    val downs = cases.filter(_.outcome == Down)
    downs.foreach(c => withClue(s"${c.name}: ")(replay.seen(c) shouldBe recording.seen(c)))
    downs.filter(_.shape.withHeaders == false).filterNot(gapFor).map(_.name) shouldBe Nil
  }

  "the contract" should "have a round-trip case for every public member of HttpFetch" in {
    val covered = shapes.map(_.member).toSet
    withClue(s"HttpFetch members with no round-trip shape in this spec (add one): ") {
      (HttpFetchRoundTripSpec.contract -- covered) shouldBe Set.empty
    }
    withClue("a shape names a member HttpFetch no longer has: ")((covered -- HttpFetchRoundTripSpec.contract) shouldBe Set.empty)
  }
}

object HttpFetchRoundTripSpec {
  /** How a case's url is answered on the wire. */
  sealed abstract class Outcome(val label: String)
  case object Ok   extends Outcome("200")
  case object Gone extends Outcome("404")
  case object Down extends Outcome("503")

  val All: List[Outcome] = List(Ok, Gone, Down)

  /** Every public, non-synthetic member of the contract by reflection, as `name(ParameterTypes)`: the scala default-argument
   *  helpers (`post$default$3`) are not members a caller reaches. */
  val contract: Set[String] = classOf[HttpFetch].getMethods.toSet
    .filterNot(m => m.isSynthetic || m.getName.contains('$'))
    .map(m => s"${m.getName}(${m.getParameterTypes.map(_.getSimpleName).mkString(",")})")
}

package tools

import scala.annotation.nowarn
import models.Country

import java.nio.file.Path

/**
 * A "Record scrape fixtures" recording opened WITHOUT Mongo: one country's archived scrapes
 * (`cinema-scrapes-<cc>.json.gz`) and the fetch a hermetic leg replays its answers through — the recorded
 * `enrichment-<cc>` tree, then the verdicts remembered beside it ([[RememberedVerdicts]], read-only), then a
 * [[GapLeaf]] that names every request neither answers. What `integration.IdentityShadow` and `scripts.IdentitySlice`
 * both read a recording through.
 */
@nowarn("msg=unused import")
object RecordedCorpus {
  import services.identity.vocabulary.*
  import services.identity.measures.*

  /** An archived scrape, in either package a ref keeps it: `models` since 2026-11-18, `services.scrapes` before (this file
   *  is compiled into old refs by scripts/identity-slice; services.identity.OlderRefs). */
  @nowarn("msg=unused import")
  object Archived { import models.*, services.scrapes.*; type Row = ArchivedScrape }

  /** One country's recording, opened: its archived scrapes, the replay fetch, its gap leaf and the gaps it named. */
  @nowarn("msg=unused import")
  final class Opened(val country: Country, val rows: Seq[Archived.Row], val fetch: HttpFetch, val leaf: GapLeaf, val missing: MissingFixtures) {
    // The identity adapters, in either package a ref keeps them (OlderRefsPackage: services.identity.adapters before
    // 2026-11-18, services.identityadapters since).
    import services.identity.*, services.identity.adapters.*, services.identityadapters.*, services.tmdb.*, services.agreementasks.*, services.identitystaging.*, services.lookupfill.*, services.identityvenuepages.*, services.identityprojection.*, services.identitymodel.*

    /** The gaps met so far, as `TmdbIdentityLookups` tells a gap from an answer: the leaf's one counter, lookups taking turns. */
    def gaps: TmdbIdentityLookups.Gaps = CountedGaps(() => leaf.met)
  }

  /** A replay's world is its recording (R1, the owner, 2026-12-04: every wait ends): each question had its one try when
   *  the recording was made, so every question counts as ATTEMPTED and, unless the recording answers it, GIVEN UP ON --
   *  decided without, never waited on. The settle rule's reads of a question (the agreement stage's `attempted` and
   *  `givenUp`) in every replay: the identity slices' (scripts.IdentitySlice) and the fixture boots' (FixtureTestWiring). */
  val settled: Any => Boolean = _ => true

  /** What a replay's lookup reads for a question its world -- the recording, and prod's filed answers -- holds no answer
   *  to ([[settled]]): given up on, `Answer.Failed` (fix 4b), as the worker's question memory reads one past its tries.
   *  Read by name because the old refs this file compiles into predate `Answer.Failed`; there it is `Unknown`, as those
   *  refs read a miss. Their `Answer` is `services.identity`'s (vocabulary's since 2026-11-20), hence the import. */
  def givenUp[A] = GivenUp.answer[A]

  @nowarn("msg=unused import")
  private object GivenUp {
    import services.identity.*
    def answer[A]: Answer[A] =
      scala.util.Try(Answer.getClass.getField("Failed").get(null)).getOrElse(Answer.Unknown).asInstanceOf[Answer[A]]
  }

  /** `corpus` (a `cinema-scrapes-<cc>.json.gz`) and the `enrichment-<cc>` tree under `root`; `leafOf` wraps the gap leaf
   *  (a live leaf for the capture; the leaf itself for a hermetic replay). */
  def open(country: Country, corpus: Path, root: settings.FixtureRoot, leafOf: GapLeaf => HttpFetch = identity): Opened = {
    val missing = new MissingFixtures
    val tree    = s"enrichment-${country.code}"
    val store   = new EnrichmentCacheStore {
      private val files = new FileEnrichmentCacheStore(FileEnrichmentCacheStore.beside(root, tree), FileEnrichmentCacheStore.NeverExpires)
      override def loadAll(): Map[String, CachedResponse] = files.loadAll()
      override def put(key: String, response: CachedResponse): Unit = ()
    }
    val cache = constructed(classOf[EnrichmentCache], store)
    val leaf  = new GapLeaf(missing)
    cache.preload()
    val fetch = replayChain(new clients.tools.FakeHttpFetch(tree, strict = true, foldYear = false, root = root), cache, leafOf(leaf))
    new Opened(country, CorpusFixture.readFrom(corpus), fetch, leaf, missing)
  }

  /** A full corpus's chain: the recorded `tree`, then the remembered verdicts in `cache` ([[RememberedVerdicts]],
   *  read-only), then `leaf` for a request neither answers. */
  def replayChain(tree: HttpFetch, cache: EnrichmentCache, leaf: HttpFetch): HttpFetch =
    constructed(classOf[FallbackHttpFetch], Seq("tree" -> tree, "verdicts" -> new RememberedVerdicts(cache, leaf)))

  /** `new T(first, …)`, every later parameter the wiring's `Stopwatch.System` where it takes a [[Stopwatch]] and its
   *  default otherwise. Built BY NAME because identity-slice drops this file into refs older than the required
   *  stopwatch (EnrichmentCache's and FallbackHttpFetch's, 2026-10-19), whose second parameter was a defaulted
   *  function instead; `services.identity.OlderRefs` is the test tree's, out of this fixtures file's reach. */
  private[tools] def constructed[T](cls: Class[T], first: AnyRef): T = {
    val constructor = cls.getConstructors.maxBy(_.getParameterCount)
    lazy val companion = Class.forName(cls.getName + "$").getField("MODULE$").get(null)
    val rest = constructor.getParameterTypes.toSeq.zipWithIndex.drop(1).map { case (kind, index) =>
      if (kind.isAssignableFrom(classOf[Stopwatch])) Stopwatch.System
      else companion.getClass.getMethod(s"$$lessinit$$greater$$default$$${index + 1}").invoke(companion)
    }
    constructor.newInstance((first +: rest)*).asInstanceOf[T]
  }

  /** The verdicts a recording remembered beside its tree, READ-ONLY: a remembered answer is answered, a remembered failure
   *  thrown as it was, and anything else asked of `leaf` every time. Never a [[CachingEnrichmentFetch]], which remembers
   *  what `leaf` answered for the rest of the run: the gap leaf's empty stand-in then answered every later ask of the same
   *  request as though the source had — the chain-wide Cineworld detail, a gap for the first venue asking, read
   *  "read, empty" for the other 76, and never read again (UK RBO Macbeth, 2026-10-07). */
  final class RememberedVerdicts(cache: EnrichmentCache, leaf: HttpFetch) extends HttpFetch {
    private def held[A](key: String, url: String)(answer: PartialFunction[CachedResponse, A])(orElse: => A): A =
      cache.lookup(key) match {
        case Some(failed: CachedResponse.Failed) => throw CachingEnrichmentFetch.revive(failed, url)
        case Some(response) if answer.isDefinedAt(response) => answer(response)
        case _ => orElse
      }
    private val body: PartialFunction[CachedResponse, String] = { case CachedResponse.Body(text) => text }
    override def get(url: String): String = held(CachingEnrichmentFetch.keyOf("GET", url), url)(body)(leaf.get(url))
    override def get(url: String, headers: Map[String, String]): String =
      held(CachingEnrichmentFetch.keyOf("GET", url), url)(body)(leaf.get(url, headers))
    override def getBytes(url: String): Array[Byte] =
      held(CachingEnrichmentFetch.keyOf("BYTES", url), url) { case b: CachedResponse.Bytes => b.bytes }(leaf.getBytes(url))
    override def post(url: String, body: String, contentType: String): String =
      held(CachingEnrichmentFetch.keyOf("POST", url, Some(body)), url)(this.body)(leaf.post(url, body, contentType))
  }

  /** A replay counting the requests it could not answer in one counter (`misses`): a lookup during which it grew met a
   *  gap. The counter is the replay's, not the lookup's, so lookups take turns (one permit; a read is a client call, never
   *  another lookup, so a turn never nests). JDK-only and in this tool file: scripts/identity-slice compiles it into refs
   *  from before `tools.concurrent` and `toAnswer` (main.yml's old-ref compile, Main 3415). */
  @nowarn("msg=unused import")
  object CountedGaps {
    import services.identity.*, services.identity.adapters.*, services.identityadapters.*, services.tmdb.*, services.agreementasks.*, services.identitystaging.*, services.lookupfill.*, services.identityvenuepages.*, services.identityprojection.*, services.identitymodel.*

    def apply(misses: () => Long): TmdbIdentityLookups.Gaps = new TmdbIdentityLookups.Gaps {
      private val turn = new java.util.concurrent.Semaphore(1)
      def answered[A](read: => A): Answer[A] = {
        turn.acquire()
        try {
          val before = misses()
          scala.util.Try(read).toOption.filter(_ => misses() == before).fold[Answer[A]](Answer.Unknown)(Answer.Known(_))
        } finally turn.release()
      }
    }
  }

  /** The end of a full corpus's chain: a request the recorded tree and verdicts cannot answer is
   *  NAMED in `missing` and answered EMPTY, as a remembered 404 would be. A hermetic leaf throws
   *  instead, and on the US corpus one such throw inside a director walk aborted the whole boot;
   *  the shadow comparison wants the pipeline's answer with the gap, not no answer. The resolver
   *  still sees every gap as `Unknown` through `met`, which counts EVERY gap met — `missing`
   *  names each once, so counting it would read a repeated gap as the empty answer. */
  final class GapLeaf(missing: MissingFixtures) extends HttpFetch {
    private val gaps    = new java.util.concurrent.atomic.AtomicLong()
    private val gapKeys = java.util.concurrent.ConcurrentHashMap.newKeySet[SliceHttp.Request]()
    def met: Long = gaps.get()
    /** [[met]], for a ref's own SliceHttpSpec (from before 2026-12-07) compiled against this file by scripts/identity-slice:
     *  the leaf counts its gaps in one counter now, not per thread. */
    def metOnThread: Long = met
    /** Whether `request` met a gap: what tells one request's gap from another's when they read side by side. */
    def hasMet(request: SliceHttp.Request): Boolean = gapKeys.contains(request)
    private def gap(request: SliceHttp.Request): Unit = {
      val key = s"${request.method} ${request.url}"
      gaps.incrementAndGet(); gapKeys.add(request); missing.record(key, key)
    }
    override def get(url: String): String = { gap(SliceHttp.Request("GET", url, None)); "{}" }
    override def get(url: String, headers: Map[String, String]): String = { gap(SliceHttp.Request("GET", url, None)); "{}" }
    override def getBytes(url: String): Array[Byte] = { gap(SliceHttp.Request("BYTES", url, None)); Array.emptyByteArray }
    override def post(url: String, body: String, contentType: String): String = { gap(SliceHttp.Request("POST", url, Some(body))); "{}" }
  }
}

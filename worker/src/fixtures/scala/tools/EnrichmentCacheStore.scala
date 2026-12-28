package tools

/**
 * One remembered outcome of an enrichment HTTP call — a body, raw bytes, or the
 * FAILURE the call ended in.
 *
 * Failures are first-class on purpose. A convergence run's determinism depends on
 * the second pass seeing exactly what the first one saw, and for a good half of
 * a country's corpus what the first pass saw was "TMDB has never heard of this
 * title" (404) or "no Metacritic slug under that name". Remembering only the
 * successes would leave every one of those re-asking the live service on every
 * pass, which is both the slow half of the sweep and the half most likely to
 * answer differently the second time.
 */
sealed trait CachedResponse {
  /** Whether this answer says something about the REQUEST rather than about the moment: a body,
   *  or a failure whose status describes the URL (404, 410). A timeout, a 5xx or a 429 is a
   *  failed read, and a failed read is not data — it never replaces a definitive answer. */
  def definitive: Boolean
}
object CachedResponse {
  /** A reply's body. `contentType` and `finalUrl` are what the reply said beyond it (a typed reply, a redirect's target);
   *  absent, as every entry stored before they were kept, the reply is its body alone. */
  final case class Body(text: String, contentType: Option[String] = None, finalUrl: Option[String] = None) extends CachedResponse {
    def definitive = true
    def reply: HttpReply = HttpReply(text, contentType, finalUrl = finalUrl)
  }

  /** A reply's raw bytes, with the same optional details as [[Body]]. */
  final case class Bytes(base64: String, contentType: Option[String] = None, finalUrl: Option[String] = None) extends CachedResponse {
    def definitive = true
    def bytes: Array[Byte] = java.util.Base64.getDecoder.decode(base64)
    def reply: HttpReply   = HttpReply(new String(bytes, java.nio.charset.StandardCharsets.UTF_8), contentType, finalUrl = finalUrl)
  }

  final case class Failed(status: Option[Int], method: String, message: String) extends CachedResponse {
    def definitive: Boolean = status.exists(HttpStatusException.isDurable)
  }

  def ofBytes(bytes: Array[Byte]): Bytes = Bytes(java.util.Base64.getEncoder.encodeToString(bytes))

  /** A reply remembered as the raw bytes of its body: what a header-less read is filed as (`BYTES`), with its details. */
  def bytesOfReply(reply: HttpReply): Bytes =
    ofBytes(reply.body.getBytes(java.nio.charset.StandardCharsets.UTF_8)).copy(contentType = reply.contentType, finalUrl = reply.finalUrl)

  /** What to keep of a failure. Status-bearing failures keep their code; anything else (a
   *  timeout, a reset socket) keeps its class name so a puzzling miss can be diagnosed later. */
  def failureOf(failure: Throwable, method: String): Failed = failure match {
    case status: HttpStatusException => Failed(Some(status.code), status.method, status.getMessage)
    case other                       => Failed(None, method, s"${other.getClass.getName}: ${other.getMessage}")
  }
}

/**
 * Where an [[EnrichmentCache]]'s remembered responses live between runs.
 *
 * The seam is deliberately drawn at STORAGE and nowhere else: which URLs are worth
 * a key, how a failure is encoded and revived, when a hit counts as a hit — all of
 * that lives above this line in `EnrichmentCache` and `CachingEnrichmentFetch`, so
 * the Mongo store and the in-memory one cannot disagree about any of it. A store
 * only has to hand back what it was given.
 */
trait EnrichmentCacheStore {
  /** Every unexpired entry, read in ONE round-trip — the whole point of the
   *  preload (see [[EnrichmentCache.preload]]). */
  def loadAll(): Map[String, CachedResponse]

  def put(key: String, response: CachedResponse): Unit

  /** Release whatever this store holds open. A no-op for the stores that hold
   *  nothing — a directory and a map both close themselves — and the Mongo one's
   *  client shutdown. Here rather than on the concrete class so a caller can hold
   *  the abstraction and still tidy up after it. */
  def close(): Unit = ()
}

/** The test double. Holds what it was given; no expiry, because a spec that wants
 *  to test expiry constructs the state it wants directly. */
class InMemoryEnrichmentCacheStore(initial: Map[String, CachedResponse] = Map.empty) extends EnrichmentCacheStore {
  private val entries    = new java.util.concurrent.ConcurrentHashMap[String, CachedResponse]()
  private val writeCount = new java.util.concurrent.atomic.AtomicInteger(0)

  initial.foreach { case (key, response) => entries.put(key, response) }

  /** Writes seen since construction, for a spec asserting the cache wrote THROUGH
   *  rather than merely answering from its own memory. */
  def writes: Int = writeCount.get()

  override def loadAll(): Map[String, CachedResponse] = {
    import scala.jdk.CollectionConverters.*
    entries.asScala.toMap
  }

  override def put(key: String, response: CachedResponse): Unit = {
    entries.put(key, response)
    writeCount.incrementAndGet()
    ()
  }
}

/** A store nothing can reach — the CI shape where the cache URI names a tunnel that
 *  was never started, so the driver blocks for its server-selection timeout and then
 *  throws. Counts what it was ASKED, which is the number that matters: the point of
 *  the write circuit is that the count stops climbing. */
class UnreachableEnrichmentCacheStore(message: String = "no server available") extends EnrichmentCacheStore {
  private val attemptCount = new java.util.concurrent.atomic.AtomicInteger(0)

  def attempts: Int = attemptCount.get()

  override def loadAll(): Map[String, CachedResponse] = throw new RuntimeException(message)

  override def put(key: String, response: CachedResponse): Unit = {
    attemptCount.incrementAndGet()
    throw new RuntimeException(message)
  }
}

/** Fails its first `failFirst` writes and accepts everything after — the tunnel that
 *  drops and comes back, which is why the circuit reopens rather than latching. */
class IntermittentEnrichmentCacheStore(failFirst: Int) extends EnrichmentCacheStore {
  private val attemptCount = new java.util.concurrent.atomic.AtomicInteger(0)
  private val writeCount   = new java.util.concurrent.atomic.AtomicInteger(0)

  def attempts: Int = attemptCount.get()
  def writes: Int   = writeCount.get()

  override def loadAll(): Map[String, CachedResponse] = Map.empty

  override def put(key: String, response: CachedResponse): Unit =
    if attemptCount.incrementAndGet() <= failFirst then throw new RuntimeException("store not ready")
    else writeCount.incrementAndGet()
}

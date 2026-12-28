package tools

import java.time.{Clock, Duration, Instant, ZoneId, ZoneOffset}
import java.util.concurrent.atomic.{AtomicInteger, AtomicReference}

import com.github.benmanes.caffeine.cache.Ticker

/** A [[java.time.Clock]] a spec moves by hand, so anything that measures an AGE or an
 *  expiry can be asserted to the second instead of raced against wall time — the ONE
 *  hand-moved clock every module's specs share (`NoSleepInTestsSpec` refuses another). */
final class MutableClock(start: Instant) extends Clock {
  private val now = new AtomicReference[Instant](start)
  def advance(d: Duration): Unit          = { now.updateAndGet(_.plus(d)); () }
  def advanceSeconds(seconds: Long): Unit = advance(Duration.ofSeconds(seconds))
  def advanceMillis(millis: Long): Unit   = advance(Duration.ofMillis(millis))
  /** Jump to `at` — backwards too, for a spec proving a rewound clock changes nothing. */
  def setTo(at: Instant): Unit            = now.set(at)
  override def instant(): Instant         = {
    val pending = beforeRead.get
    pending.filter(_._1 eq Thread.currentThread).foreach { (_, action) => if beforeRead.compareAndSet(pending, None) then action() }
    reads.incrementAndGet()
    val step = movesEachRead.get
    now.getAndUpdate(_.plus(step))
  }

  /** How many times the clock was read: a unit of work that reads once leaves 1 here (CLAUDE.md, "Read once"). */
  def readCount: Int = reads.get
  private val reads = new AtomicInteger(0)

  /** Move by `d` after every read, so a unit of work that reads the clock twice gets two different answers: a spec
   *  of "read once" sets a year and asserts the work saw one. */
  def movingEachReadBy(d: Duration): this.type = { movesEachRead.set(d); this }
  private val movesEachRead = new AtomicReference[Duration](Duration.ZERO)

  /** Run `action` inside the next read `thread` makes, before it gets its answer: a spec holds a caller
   *  exactly between two of its steps (RatingRunCensusSpec) without a timing. Once, then cleared. */
  def onNextReadBy(thread: Thread)(action: => Unit): Unit = beforeRead.set(Some((thread, () => action)))
  private val beforeRead = new AtomicReference[Option[(Thread, () => Unit)]](None)
  override def getZone: ZoneId            = ZoneOffset.UTC
  override def withZone(zone: ZoneId): Clock = this

  /** The same moved-by-hand time as a Caffeine [[Ticker]], for a cache that expires entries
   *  by `expireAfterWrite`: advancing this clock ages them. Nanoseconds since `start`. */
  val ticker: Ticker = () => Duration.between(start, now.get).toNanos
}

package services.identitymodel

import ch.qos.logback.classic.Level
import models.{CinemaMovie, Helios, Movie, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.ListingReadiness
import services.identity.measures.Listing
import services.identity.vocabulary.Question
import services.movies.SingleCountryNormalizer
import services.tmdb.PendingListingStore
import services.tmdb.PendingListingStore.Pending
import tools.LogCapture
import tools.ThePoint.thePoint

/** What a take-up of the input gate tells its metrics, its log and its store: the held rows read back, one resumed. */
class ModelInputGateSpec extends AnyFlatSpec with Matchers {
  private val normalizer = SingleCountryNormalizer.titleNormalizer
  private def listing(n: Int): Listing =
    Listing.of(Helios, CinemaMovie(Movie(s"Film $n"), Helios, None, Some(s"https://example.org/helios/$n"), None, Nil, Nil, Nil), normalizer)

  private val questions = Seq(4, 3, 2, 1).map(n => Question.Record(TmdbId(n)))
  private val gateLog   = classOf[ModelInputGate].getName

  /** Readiness that awaits `questions` of every listing, and records what it was asked. */
  private final class Awaiting(waits: Set[Question]) extends ListingReadiness {
    var asked = Seq.empty[(Listing, Set[Question])]
    def awaiting(listing: Listing): Set[Question] = waits
    def ask(listing: Listing, questions: Set[Question]): Unit = asked :+= (listing -> questions)
  }

  /** A store of `rows` that counts its updates, or whose read fails. */
  private final class CountingStore(rows: Seq[Pending], failRead: Boolean = false) extends PendingListingStore {
    var updates = Seq.empty[(Seq[Pending], Seq[models.ListingKey])]
    def read(): Seq[Pending] = if (failRead) throw new RuntimeException("store down") else rows
    def update(pending: Seq[Pending], released: Iterable[models.ListingKey]): Unit = updates :+= (pending -> released.toSeq)
  }

  private final class Told extends IdentityModelMetrics {
    var held      = Seq.empty[(Int, Double)]
    var promotions = Seq.empty[(Seq[Double], IdentityModelMetrics.Phase)]
    var bounds    = Seq.empty[Seq[Double]]
    def batch(batch: ModelBatch): Unit = (); def rebuilt(): Unit = (); def takeUpFailed(): Unit = ()
    override def held(count: Int, oldestSeconds: Double): Unit = held :+= (count -> oldestSeconds)
    override def promoted(heldSeconds: Seq[Double], phase: IdentityModelMetrics.Phase): Unit = promotions :+= (heldSeconds -> phase)
    override def bounded(heldSeconds: Seq[Double]): Unit = bounds :+= heldSeconds
  }

  "a take-up over no held rows" should "tell nothing was promoted, log nothing and write nothing" in {
    val store   = new CountingStore(Nil)
    val metrics = new Told
    val present = Seq(listing(1), listing(2))
    var taken   = Seq.empty[Listing]
    val events  = LogCapture.thisThread(gateLog, Some(Level.DEBUG)) {
      taken = new ModelInputGate(ListingReadiness.Always, store, metrics).resume(present, now = 5000L)
    }
    thePoint {
      taken shouldBe present
      (store.updates, metrics.promotions, metrics.bounds) shouldBe (Nil, Nil, Nil)
      metrics.held.last shouldBe (0 -> 0.0)
      events shouldBe empty
    }
  }

  "a take-up over an unreadable store" should "hold nothing back, and warn once of the unread rows" in {
    val store   = new CountingStore(Nil, failRead = true)
    val present = Seq(listing(1))
    var taken   = Seq.empty[Listing]
    val events  = LogCapture.thisThread(gateLog) { taken = new ModelInputGate(new Awaiting(questions.toSet), store, new Told).resume(present, now = 0L) }
    taken shouldBe present
    events.map(e => e.getLevel -> e.getFormattedMessage) shouldBe
      Seq(Level.WARN -> "identity model: the held listings could not be read -- none held: java.lang.RuntimeException: store down")
  }

  "a take-up over 22 held rows" should "log the oldest twenty by name, wait and first three questions, and the stored version they keep" in {
    val waits  = new Awaiting(questions.toSet)
    val rows   = (1 to 22).map(n => Pending(listing(n).key, Option.when(n % 2 == 0)(listing(n + 100)), since = 600000L - n * 60000L))
    val store  = new CountingStore(rows)
    val events = LogCapture.thisThread(gateLog) { new ModelInputGate(waits, store, new Told, java.time.Duration.ofDays(1)).resume((1 to 22).map(listing), now = 900000L); () }
    val ids    = questions.flatMap(_.id).sorted.take(3).mkString(", ")
    val oldest = rows.sortBy(_.since).take(20).map { row =>
      s"; ${ModelInputGate.described(row.key)} held ${(900000L - row.since) / 60000} min on $ids" + (if (row.ready.isEmpty) " (no version taken in)" else "")
    }.mkString
    events.map(e => e.getLevel -> e.getFormattedMessage) shouldBe
      Seq(Level.INFO -> ("identity model: 22 listing(s) held on their questions resumed, 0 released" + oldest))
  }

  "a take-up over rows whose listing is billed no more" should "count them released in its line" in {
    val store  = new CountingStore(Seq(Pending(listing(9).key, None, 1000L)))
    val events = LogCapture.thisThread(gateLog) { new ModelInputGate(ListingReadiness.Always, store, new Told).resume(Seq(listing(1)), now = 2000L); () }
    events.map(_.getFormattedMessage) shouldBe Seq("identity model: 0 listing(s) held on their questions resumed, 1 released")
  }

  "a take-up past the bound" should "take a row still waiting in at once and count its wait as bounded, not promoted" in {
    val store   = new CountingStore(Seq(Pending(listing(1).key, None, 0L)))
    val metrics = new Told
    val gate    = new ModelInputGate(new Awaiting(questions.toSet), store, metrics, java.time.Duration.ofMinutes(1))
    gate.resume(Seq(listing(1)), now = 61000L) shouldBe Seq(listing(1))
    thePoint {
      metrics.bounds shouldBe Seq(Seq(61.0))
      metrics.promotions shouldBe Nil
      store.updates.map(_._2) shouldBe Seq(Seq(listing(1).key))
    }
  }

  "a take-up of a row still waiting" should "hold it again, ask its questions again and keep the stored version meanwhile" in {
    val waits = new Awaiting(Set(questions.head))
    val store = new CountingStore(Seq(Pending(listing(1).key, Some(listing(2)), 0L)))
    val gate  = new ModelInputGate(waits, store, new Told)
    gate.resume(Seq(listing(1)), now = 1000L) shouldBe Seq(listing(2))
    thePoint {
      waits.asked shouldBe Seq(listing(1) -> Set(questions.head))
      gate.heldVersions shouldBe Seq(listing(1))
    }
  }

  "a gate given no metrics" should "take a listing up all the same" in {
    new ModelInputGate(ListingReadiness.Always, new CountingStore(Nil)).resume(Seq(listing(1)), now = 0L) shouldBe Seq(listing(1))
  }
}

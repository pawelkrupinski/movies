package services.identitymodel

import java.time.{Duration, LocalDateTime}

import ch.qos.logback.classic.Level
import models.{CinemaMovie, Helios, ListingKey, Movie, Showtime}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.{IncrementalResolver, InMemoryIdentityModelStore, ListingRetention, NoFilmLookups, IdentityCalibration}
import services.identity.ListingRetention.Departed
import services.identity.measures.Listing
import services.movies.SingleCountryNormalizer
import services.tmdb.RetainedListingStore
import tools.LogCapture
import tools.ThePoint.thePoint

/** The kept listings' bookkeeping over a store that records what it was asked: what a take-up reads, writes and says, and
 *  what a drain writes only when a departure moved. */
class ListingRetainerSpec extends AnyFlatSpec with Matchers {
  private val normalizer = SingleCountryNormalizer.titleNormalizer
  private val show       = Showtime(LocalDateTime.of(2099, 3, 1, 18, 0), None)
  private def listing(n: Int): Listing = Listing.of(Helios, CinemaMovie(Movie(s"Film $n"), Helios, None,
    Some(s"https://example.org/helios/$n"), None, Nil, Nil, Seq(show)), normalizer)

  private val window = Duration.ofDays(7)
  private val now    = 30L * 86400000L
  private def daysAgo(days: Long) = now - days * 86400000L
  private val retainerLog = classOf[ListingRetainer].getName

  /** A store holding `rows` that records every call; `failWrites` makes each write throw. */
  private final class Recording(rows: Option[Seq[Departed]], failReads: Boolean = false, failWrites: Boolean = false) extends RetainedListingStore {
    var calls = Seq.empty[String]
    var replaced = Seq.empty[Departed]
    def read(): Option[Seq[Departed]] = { calls :+= "read"; if (failReads) throw new RuntimeException("boom") else rows }
    def update(departed: Seq[Departed], released: Iterable[ListingKey], at: Long): Unit = { calls :+= "update"; if (failWrites) throw new RuntimeException("boom") }
    def replace(departed: Seq[Departed], at: Long): Unit = { calls :+= "replace"; replaced = departed; if (failWrites) throw new RuntimeException("boom") }
    def delete(keys: Iterable[ListingKey]): Unit = { calls :+= "delete"; if (failWrites) throw new RuntimeException("boom") }
  }
  private def retainerOver(store: RetainedListingStore): ListingRetainer =
    ListingRetainer.of(ListingRetainer.Settings(store, window = window), normalizer, IdentityModelMetrics.Silent)

  "the line of twins deleted" should "say how many, and that a take-up deleted them" in {
    ListingRetainer.twinsLine(3, IdentityModelMetrics.Phase.Drain) shouldBe
      "identity model: 3 departed listing(s) deleted as twins of a listing billed again under another key"
    ListingRetainer.twinsLine(2, IdentityModelMetrics.Phase.Boot) shouldBe
      "identity model: 2 departed listing(s) deleted as twins of a listing billed again under another key (take-up)"
  }

  "a store read" should "be written when anything was read, never written when nothing was" in {
    (ListingRetainer.StoreRead.of(Some(Nil)), ListingRetainer.StoreRead.of(None)) shouldBe
      (ListingRetainer.StoreRead.Written, ListingRetainer.StoreRead.NeverWritten)
  }

  "a take-up of a written store" should "rewrite it for a listing departed before departures were dated, whatever else it holds" in {
    val stored = Seq(Departed(listing(1), daysAgo(2)), Departed(listing(2), ListingRetention.Unknown))
    val resumed = ListingRetainer.resumption(ListingRetainer.StoreRead.Written, stored, Nil, now, window)
    thePoint {
      resumed.live shouldBe Seq(Departed(listing(1), daysAgo(2)), Departed(listing(2), now))
      resumed.rewrite shouldBe true
    }
  }

  "a take-up with nothing billed" should "resume nothing, read nothing, write nothing and say nothing" in {
    val store  = new Recording(Some(Seq(Departed(listing(1), daysAgo(9)))))
    var kept   = Seq(listing(5))
    val events = LogCapture.thisThread(retainerLog, Some(Level.DEBUG)) { kept = retainerOver(store).resumed(Nil, now) }
    thePoint {
      kept shouldBe Nil
      (store.calls, events) shouldBe (Nil, Nil)
    }
  }

  "a take-up over an unreadable store" should "resume none and warn of it" in {
    val store  = new Recording(None, failReads = true)
    var kept   = Seq(listing(5))
    val events = LogCapture.thisThread(retainerLog) { kept = retainerOver(store).resumed(Seq(listing(1)), now) }
    kept shouldBe Nil
    events.map(e => e.getLevel -> e.getFormattedMessage) shouldBe
      Seq(Level.WARN -> "identity model: the departed listings could not be read -- none resumed: java.lang.RuntimeException: boom")
  }

  "a take-up that finds the store as it should be" should "write nothing back" in {
    val store = new Recording(Some(Seq(Departed(listing(1), daysAgo(2)))))
    retainerOver(store).resumed(Seq(listing(3)), now)
    store.calls shouldBe Seq("read")
  }

  "a take-up whose rewrite fails" should "log the failed write at ERROR, and carry on" in {
    val store  = new Recording(None, failWrites = true)
    val events = LogCapture.thisThread(retainerLog) { retainerOver(store).resumed(Seq(listing(3)), now); () }
    store.calls shouldBe Seq("read", "replace")
    events.map(e => e.getLevel -> e.getFormattedMessage) shouldBe
      Seq(Level.ERROR -> "identity model: the departed listings could not be written: java.lang.RuntimeException: boom")
  }

  "a drain that bills only listings never departed" should "write nothing to the store" in {
    val store  = new Recording(Some(Nil))
    val engine = new IncrementalResolver(NoFilmLookups, normalizer, IdentityCalibration.resolver, store = new InMemoryIdentityModelStore)
    val (seen, gone) = retainerOver(store).retaining(engine, Seq(listing(1), listing(2)), Nil, now)
    thePoint {
      (seen, gone) shouldBe (Seq(listing(1), listing(2)), Nil)
      store.calls shouldBe Nil
    }
  }

  "the kept set of a drain with nothing departed or kept" should "let the leaving keys go without reading the model's listings" in {
    val retainer = retainerOver(new Recording(Some(Nil)))
    val seen     = ListingRetainer.Seen.of(Seq(listing(1)))
    def unread: Iterator[Listing] = throw new IllegalStateException("the model's listings were read")
    retainer.rekept(unread, Nil, Set.empty, seen, Set(listing(2).key), now) shouldBe ListingRetainer.Rekept(Nil, Seq(listing(2).key), Set.empty)
    retainer.rekept(Iterator.empty, Nil, Set(listing(4).key), seen, Set(listing(2).key), now).dropped.toSet shouldBe Set(listing(2).key, listing(4).key)
  }

  "a take-up of a store never written" should "date the departed listings the history last held now, and write them" in {
    val store    = new Recording(None)
    val retainer = ListingRetainer.of(ListingRetainer.Settings(store, heldBefore = () => Seq(listing(1)), window = window), normalizer, IdentityModelMetrics.Silent)
    retainer.resumed(Seq(listing(2)), now)
    thePoint {
      store.calls shouldBe Seq("read", "replace")
      store.replaced shouldBe Seq(Departed(listing(1), now))
    }
  }
}

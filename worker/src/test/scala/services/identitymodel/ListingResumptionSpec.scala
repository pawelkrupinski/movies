package services.identitymodel

import java.time.{Duration, LocalDateTime}

import models.{CinemaMovie, Helios, Movie, Showtime}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.ListingRetention
import services.identity.ListingRetention.Departed
import services.identity.measures.Listing
import services.movies.SingleCountryNormalizer
import tools.ThePoint.thePoint

/** What a take-up resumes of the stored departed listings, decided over the values read: no store, history or clock. */
class ListingResumptionSpec extends AnyFlatSpec with Matchers {

  private val normalizer = SingleCountryNormalizer.titleNormalizer
  private val show       = Showtime(LocalDateTime.of(2099, 3, 1, 18, 0), None)
  private def listing(n: Int): Listing = Listing.of(Helios, CinemaMovie(Movie(s"Film $n"), Helios, None,
    Some(s"https://example.org/helios/$n"), None, Nil, Nil, Seq(show)), normalizer)

  private val window = Duration.ofDays(7)
  private val now    = 30L * 86400000L
  private def daysAgo(days: Long) = now - days * 86400000L

  "a take-up" should "resume the departed listings within the window, not billed, and leave a store that holds just those" in {
    val stored  = Seq(Departed(listing(1), daysAgo(2)), Departed(listing(2), daysAgo(3)))
    thePoint {
      ListingRetainer.resumption(ListingRetainer.StoreRead.Written, stored, present = Seq(listing(3)), now, window) shouldBe
        ListingRetainer.Resumption(stored, Set.empty, aged = 0, rewrite = false)
    }
  }

  it should "say what it resumed, and nothing when the store held none" in {
    val resumed = ListingRetainer.Resumption(Seq(Departed(listing(1), daysAgo(2))), Set.empty, aged = 1, rewrite = true)
    thePoint {
      ListingRetainer.resumedLine(2, 1, resumed, window) shouldBe Some("identity model: 1 kept listing(s) resumed of 1 departed, 1 past 7 days")
      ListingRetainer.resumedLine(0, 0, ListingRetainer.Resumption(Nil, Set.empty, aged = 0, rewrite = false), window) shouldBe None
    }
  }

  it should "rewrite the store when a listing aged past the window or is billed again" in {
    val stored  = Seq(Departed(listing(1), daysAgo(2)), Departed(listing(2), daysAgo(9)), Departed(listing(3), daysAgo(1)))
    val resumed = ListingRetainer.resumption(ListingRetainer.StoreRead.Written, stored, present = Seq(listing(3)), now, window)
    thePoint {
      resumed.live shouldBe Seq(Departed(listing(1), daysAgo(2)))
      resumed.aged shouldBe 1
      resumed.rewrite shouldBe true
    }
  }

  it should "date the history's undated listings now, and write them, when the store was never written" in {
    val resumed = ListingRetainer.resumption(ListingRetainer.StoreRead.NeverWritten, Seq(Departed(listing(1), ListingRetention.Unknown)), Nil, now, window)
    thePoint {
      resumed.live shouldBe Seq(Departed(listing(1), now))
      resumed.rewrite shouldBe true
    }
  }

  "the departures of a drain" should "be the billed listings leaving, with their facts as last held and the drain's time" in {
    val held   = Map(listing(1).key -> listing(1))
    val found  = ListingRetainer.departures(Seq(listing(1).key), ListingRetainer.Seen.of(Seq(listing(3))), Nil, _ => false, held.get, now)
    thePoint {
      found shouldBe ListingRetainer.Departures(Map(listing(1).key -> Departed(listing(1), now)), Set.empty)
    }
  }

  it should "not depart a listing held as kept, billed again, or unknown to the model" in {
    val held = Map(listing(1).key -> listing(1), listing(2).key -> listing(2))
    val found = ListingRetainer.departures(Seq(listing(1).key, listing(2).key, listing(9).key), ListingRetainer.Seen.of(Seq(listing(2))), Nil,
      _ == listing(1).key, held.get, now)
    thePoint {
      found.left shouldBe Map.empty
    }
  }

  "the departed listings" should "age past the window and be written only when a departure moved" in {
    val departed = Seq(listing(1).key -> Departed(listing(1), daysAgo(2)), listing(2).key -> Departed(listing(2), daysAgo(9)))
    thePoint {
      ListingRetainer.aged(departed, now, window) shouldBe Seq(listing(2).key)
      ListingRetainer.departureWrite(Map.empty, Set.empty, Nil) shouldBe None
      ListingRetainer.departureWrite(Map.empty, Set(listing(1).key), Seq(listing(2).key)) shouldBe Some((Nil, Set(listing(1).key, listing(2).key)))
    }
  }
}

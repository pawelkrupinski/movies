package services.identity

import java.time.LocalDateTime
import java.util.concurrent.ConcurrentLinkedQueue

import scala.jdk.CollectionConverters.*

import models.{CinemaMovie, KinoMuza, Movie, Showtime, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.Listing
import services.identity.vocabulary.{Answer, CandidateQuery, DetailFacts}
import services.movies.SingleCountryNormalizer

/** What a source's lookups say by default and what a wrapper or a venue-pages source passes on: the announcements of a
 *  round (pages, then answered) and the questions a pages-only source leaves unknown. */
class LookupsDefaultsSpec extends AnyFlatSpec with Matchers {
  private val normalizer = SingleCountryNormalizer.titleNormalizer
  private val listing    = Listing.of(KinoMuza, CinemaMovie(Movie("Lalka"), KinoMuza, None, Some("https://example.org/lalka"), None, Nil, Nil,
    Seq(Showtime(LocalDateTime.of(2099, 3, 1, 18, 0), None))), normalizer)

  private final class Pages extends VenuePages {
    val calls = new ConcurrentLinkedQueue[String]
    def hasDetail(l: Listing): Boolean                  = true
    def detail(l: Listing): Answer[Option[DetailFacts]] = Answer.Known(None)
    override def prefetchPages(listings: Iterable[Listing]): Unit = { calls.add(s"pages ${listings.size}"); () }
    override def prefetchAnswered(): Unit                         = { calls.add("answered"); () }
  }

  "venue pages as lookups" should "announce their pages and their being answered to the pages, and know no search nor record" in {
    val pages   = new Pages
    val lookups = new VenuePageLookups(pages)

    lookups.prefetch(Nil, Nil, Seq(listing))
    lookups.prefetchAnswered()

    pages.calls.asScala.toSeq shouldBe Seq("pages 1", "answered")
    lookups.hasDetail(listing) shouldBe true
    lookups.candidates(CandidateQuery.ImdbTitled("Lalka")) shouldBe Answer.Unknown
    lookups.film(TmdbId(1)) shouldBe Answer.Unknown
  }

  "a source's pages announcement" should "be a prefetch of pages alone, and its answered announcement a no-op by default" in {
    val announced = new ConcurrentLinkedQueue[(Int, Int, Int)]
    val lookups   = new NoLookups {
      override def prefetch(queries: Iterable[CandidateQuery], films: Iterable[TmdbId], details: Iterable[Listing]): Unit = {
        announced.add((queries.size, films.size, details.size)); ()
      }
    }

    lookups.prefetchPages(Seq(listing))
    lookups.prefetchAnswered()

    announced.asScala.toSeq shouldBe Seq((0, 0, 1))
  }

  "a forwarding source" should "pass the answered announcement on to its inner source" in {
    val answered = new java.util.concurrent.atomic.AtomicInteger
    val inner    = new NoLookups { override def prefetchAnswered(): Unit = { answered.incrementAndGet(); () } }

    new ForwardingIdentityLookups(inner) {}.prefetchAnswered()

    answered.get shouldBe 1
  }

  "a source that keeps no cast nor overview" should "answer none for either" in {
    val lookups = NoLookups
    lookups.cast(TmdbId(1)) shouldBe Answer.Known(None)
    lookups.overview(TmdbId(1)) shouldBe Answer.Known(None)
  }

  "a fallback source's film" should "have no TMDB record to read: none, without asking" in {
    IdentityLookups.ofTmdbFilm(TmdbId(-5))(fail("asked")) shouldBe Answer.Known(None)
    IdentityLookups.ofTmdbFilm(TmdbId(5))(Answer.Known(Some(1))) shouldBe Answer.Known(Some(1))
  }
}

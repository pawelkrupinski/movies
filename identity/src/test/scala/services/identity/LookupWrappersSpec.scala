package services.identity

import models.{Helios, ListingKey, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.measures.Listing
import services.identity.vocabulary.{CandidateQuery, Question}
import services.movies.SingleCountryNormalizer

import scala.collection.mutable

/** The lookups that wrap others hand on what they are told: a release, a read noted, a readiness asked of every part. */
class LookupWrappersSpec extends AnyFlatSpec with Matchers {
  private val inner = new FilmTable(Nil, SingleCountryNormalizer.titleNormalizer)

  "forwarding lookups" should "hand a release on to the lookups they forward to" in {
    val calls = mutable.Buffer.empty[(Seq[CandidateQuery], Seq[TmdbId], Seq[ListingKey])]
    val behind = new ForwardingIdentityLookups(inner) {
      override def released(queries: Iterable[CandidateQuery], films: Iterable[TmdbId], details: Iterable[ListingKey]): Unit =
        calls += ((queries.toSeq, films.toSeq, details.toSeq))
    }
    val key = ListingKey.Published("Kino Muza", "Lalka", None, Nil)
    new ForwardingIdentityLookups(behind) {}.released(Seq(CandidateQuery.Title("lalka")), Seq(TmdbId(7)), Seq(key))
    calls.toSeq shouldBe Seq((Seq(CandidateQuery.Title("lalka")), Seq(TmdbId(7)), Seq(key)))
  }

  "noting lookups" should "note each read before they answer it, and answer as the lookups they wrap" in {
    val noted = mutable.Buffer.empty[LookupRead[?]]
    val noting = InterceptedLookups.noting(inner)(read => noted += read)
    noting.cast(TmdbId(7)) shouldBe inner.cast(TmdbId(7))
    noted.toSeq shouldBe Seq(LookupRead.Cast(TmdbId(7)))
  }

  "several readinesses" should "all be asked what a listing's questions are" in {
    val asked = mutable.Buffer.empty[String]
    def part(name: String) = new ListingReadiness {
      def awaiting(listing: Listing): Set[Question] = Set.empty
      def ask(listing: Listing, questions: Set[Question]): Unit = asked += name
    }
    ListingReadiness.all(part("one"), part("two")).ask(FilmTable.listing(Helios, "Lalka"), Set.empty)
    asked.toSeq shouldBe Seq("one", "two")
  }
}

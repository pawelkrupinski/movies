package services.identity

import models.{Helios, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.vocabulary.{Answer, CandidateQuery, Dependency}
import services.movies.SingleCountryNormalizer

import scala.collection.mutable

/** What a family's resolve read of its lookups is kept in a [[LookupLedger]] through a [[RecordingLookups]]: the venue
 *  pages and the other lookups by their [[Dependency]], each with the digest of its answer, and which listings' venues
 *  publish a page — the receipt a family index re-reads to find a family's answers moved. */
class RecordingLookupsSpec extends AnyFlatSpec with Matchers {
  private val table   = new FilmTable(Nil, SingleCountryNormalizer.titleNormalizer)
  private val listing = FilmTable.listing(Helios, "Lalka")

  private def recorded[A](read: IdentityLookups => A): (A, LookupLedger) = {
    val ledger = new LookupLedger
    (read(new RecordingLookups(table, ledger.record)), ledger)
  }

  "a ledger behind recording lookups" should "keep a venue page's answer under the page's dependency" in {
    val (answer, ledger) = recorded(_.detail(listing))
    ledger.answers.toMap shouldBe Map(FamilyIndex.Lookups.detail(listing.key) -> answer)
  }

  it should "keep any other lookup's answer under the dependency that names it, each digested as a receipt does" in {
    val query = CandidateQuery.Title("lalka")
    val ledger  = new LookupLedger
    val lookups = new RecordingLookups(table, ledger.record)
    val found = lookups.candidates(query)
    val cast  = lookups.cast(TmdbId(7))
    ledger.answers.toMap shouldBe Map(FamilyIndex.Lookups.search(query) -> found, FamilyIndex.Lookups.record(TmdbId(7), Dependency.Aspect.Cast) -> cast)
    ledger.reads shouldBe Map(FamilyIndex.Lookups.search(query) -> Dependency.digest(found),
      FamilyIndex.Lookups.record(TmdbId(7), Dependency.Aspect.Cast) -> Dependency.digest(cast))
  }

  it should "keep whether a listing's venue publishes a page, the answer the inner lookups gave" in {
    val (has, ledger) = recorded(_.hasDetail(listing))
    (has, ledger.detailed.toMap) shouldBe (false, Map(listing.key -> false))
  }

  it should "keep nothing of a family's answer: a family's answers are its own receipt's, not a lookup's" in {
    val ledger = new LookupLedger
    ledger.record(ReadEvent.FamilyAnswered("title|lalka", Answer.Known(1)))
    (ledger.answers.isEmpty, ledger.detailed.isEmpty) shouldBe (true, true)
  }

  "recording lookups" should "report each read to the listener once, in the order asked" in {
    val events = mutable.Buffer.empty[ReadEvent]
    val lookups = new RecordingLookups(table, events += _)
    lookups.hasDetail(listing)
    lookups.detail(listing)
    events.map(_.getClass.getSimpleName).toSeq shouldBe Seq("DetailPresence", "DetailAnswered")
  }
}

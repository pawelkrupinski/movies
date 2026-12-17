package services.identityvenuepages

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.FakeDetailEnricher
import services.cinemas.common.FilmDetail
import services.venuepages.{InMemoryVenuePageStore, VenuePage, VenuePageKey}
import models.KinoApollo

/** What the index holds of a page is what the identity model reads of it ([[VenuePageDetails]], [[IndexedVenuePageFacts]]):
 *  not the poster, the trailer or the language badge, which no reader of it reads. */
class VenuePageIndexHeldSizeSpec extends AnyFlatSpec with Matchers {
  private val Group = "kino-apollo"
  private val now   = java.time.Instant.parse("2026-12-07T22:00:00Z")

  /** A page as a scan makes it: every string new, as a Mongo read of the store's documents makes them. */
  private def page(n: Int): VenuePage = {
    def text(prefix: String, length: Int) = new String((prefix + n + "-").padTo(length, 'x').toCharArray)
    VenuePage(VenuePageKey(Group, s"http://page/$n"), VenuePage.Read(FilmDetail(
      synopsis = Some(text("synopsis", 300)), cast = Seq(text("cast-a", 14), text("cast-b", 14)), director = Seq(text("director", 14)),
      runtimeMinutes = Some(100 + n % 60), releaseYear = Some(2000 + n % 26), originalTitle = Some(text("title", 20)),
      countries = Seq(text("country", 8)), genres = Seq(text("genre", 8)),
      posterUrl = Some(text("https://cdn.example/posters/", 140)), trailerUrl = Some(text("https://video.example/trailers/", 120)),
      ageRating = Some("15"), format = List(text("NAP", 8)))), now)
  }

  private final class ScannedPages(count: Int) extends services.venuepages.ForwardingVenuePageStore(new InMemoryVenuePageStore) {
    override def foreach(onPage: VenuePage => Unit): tools.ScanOutcome = { (0 until count).foreach(n => onPage(page(n))); tools.ScanOutcome.complete }
  }

  private val reader = new FakeDetailEnricher(KinoApollo, Group)

  "The index" should "hold a page without its poster, trailer and language badge, the rest as read" in {
    val index = new VenuePageIndex(new ScannedPages(1))
    index.settle()
    val held = index.answer(reader, "http://page/0").flatten.get
    val read = page(0).outcome.asInstanceOf[VenuePage.Read].detail
    held shouldBe read.copy(posterUrl = None, trailerUrl = None, format = Nil)
  }

  it should "report no move for a page whose poster alone changed, which no reader reads" in {
    val store    = new InMemoryVenuePageStore
    val reported = scala.collection.mutable.ArrayBuffer.empty[String]
    val first    = page(0)
    store.put(first)
    val index = new VenuePageIndex(store, reported += _)
    index.settle()
    val read = first.outcome.asInstanceOf[VenuePage.Read].detail
    store.put(first.copy(outcome = VenuePage.Read(read.copy(posterUrl = Some("https://cdn.example/other.jpg")))))
    index.pageRead(Group, "http://page/0"); index.settle()
    reported shouldBe empty
    store.put(first.copy(outcome = VenuePage.Read(read.copy(synopsis = Some("another synopsis")))))
    index.pageRead(Group, "http://page/0"); index.settle()
    reported shouldBe Seq(VenuePageIndex.keyOf(Group, "http://page/0"))
  }

  it should "hold the pages of a store of 3000 within 3.5 MB (4.35 MB while it held the poster, trailer and badge)" in {
    // The heap in use is read after collections, so a spec running beside this one adds to a reading: the least of five is the structure's.
    val bytes = (1 to 5).map { _ =>
      val (index, held) = tools.costs.HeapMeter.retained { val i = new VenuePageIndex(new ScannedPages(3000)); i.settle(); i }
      index.answer(reader, "http://page/2999") should not be empty
      held
    }.min
    info(f"held by the index: ${bytes / 1e6}%.2f MB for 3000 pages")
    bytes should be < 3_500_000L
  }
}

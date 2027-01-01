package services.readmodel

import models.{CitySlug, CardId, CityScreening, ResolvedMovie, ScreeningId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.ReadOutcome

/** The reads a store that cannot project or page gets from the three whole-collection reads. */
class ReadModelReaderDefaultsSpec extends AnyFlatSpec with Matchers {

  private def reader(movies: Seq[ResolvedMovie], screenings: Seq[CityScreening]): ReadModelReader = new ReadModelReader {
    def enabled = true
    def findAllMovies() = movies
    def findAllScreenings() = screenings
    def countMovies() = ReadOutcome.Answered(movies.size.toLong)
    def countScreenings() = ReadOutcome.Answered(screenings.size.toLong)
    def streamCheckpoint() = ReadOutcome.Answered(StreamCheckpoint(0L))
    def watchMovies(onUpsert: ResolvedMovie => Unit, onDelete: CardId => Unit, from: Option[StreamCheckpoint]) = None
    def watchScreenings(onUpsert: CityScreening => Unit, onDelete: ScreeningId => Unit, from: Option[StreamCheckpoint]) = None
    def close(): Unit = ()
  }

  private val wanted = BareResolvedMovie.of("wanted", "Wanted").copy(shareCard = Some("wanted.png"))
  private val other  = BareResolvedMovie.of("other", "Other")
  private def row(film: CardId, city: String, venue: String) =
    CityScreening(ScreeningId(s"${film.value}|$city|$venue"), film, CitySlug(city), venue, None, Seq.empty)
  private val wantedRow = row(wanted._id, "poznan", "Kino Muza")
  private val otherRow  = row(other._id, "krakow", "Kino Pod Baranami")
  private val store = reader(Seq(wanted, other), Seq(wantedRow, otherRow))

  "The default reads" should "derive the card ids from the movies" in {
    store.findAllMovieIdsChecked() shouldBe ReadOutcome.Answered(Seq(wanted._id, other._id))
  }

  it should "derive each screening's id and film" in {
    store.findAllScreeningRefsChecked() shouldBe
      ReadOutcome.Answered(Seq(ScreeningRef(wantedRow._id, wantedRow.filmId), ScreeningRef(otherRow._id, otherRow.filmId)))
  }

  it should "derive one card from the whole reads, with no movie for an unknown card" in {
    store.findCard(wanted._id) shouldBe ReadOutcome.Answered(StoredCard(Some(wanted), Seq(wantedRow)))
    store.findCard(CardId("nobody")) shouldBe ReadOutcome.Answered(StoredCard(None, Nil))
  }

  it should "derive the share-card refs from the movies" in {
    store.findAllShareCardRefsChecked() shouldBe ReadOutcome.Answered(Seq(ShareCardRef(wanted._id, wanted.shareCard), ShareCardRef(other._id, other.shareCard)))
  }
}

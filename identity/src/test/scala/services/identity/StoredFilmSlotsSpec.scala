package services.identity

import models.{FilmId, Imdb, Multikino, MovieRecord, CinemaShowing, SourceData, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ratchets.testsupport.ThePoint.thePoint

/** What a stored film's slot reads to a listing's pick ([[StoredFilmSlots.pickedAlike]]) and which film owns a listing ([[StoredFilmRef.ownerOf]]). */
class StoredFilmSlotsSpec extends AnyFlatSpec with Matchers {
  private val slot = CinemaShowing(Multikino, "lalka")
  private def data(year: Option[Int] = Some(2026), raw: String = "Lalka", title: String = "Lalka", director: Seq[String] = Seq("Kowalski")) =
    SourceData(title = Some(title), rawTitle = Some(raw), releaseYear = year, director = director)
  private def held(sd: SourceData) = MovieRecord(data = Map(slot -> sd))

  "a venue slot" should "read alike to a pick only where its year, billed title, title and director are the held slot's" in {
    val was = held(data())
    StoredFilmSlots.pickedAlike(was, slot, data()) shouldBe true                              // another object, the same facts
    StoredFilmSlots.pickedAlike(was, slot, data(year = Some(2025))) shouldBe false
    StoredFilmSlots.pickedAlike(was, slot, data(raw = "Lalka (2026)")) shouldBe false
    StoredFilmSlots.pickedAlike(was, slot, data(title = "Lalka II")) shouldBe false
    StoredFilmSlots.pickedAlike(was, slot, data(director = Seq("Nowak"))) shouldBe false
    StoredFilmSlots.pickedAlike(MovieRecord(), slot, data()) shouldBe false                    // a slot the film did not hold
    thePoint { StoredFilmSlots.pickedAlike(was, Imdb, data(year = Some(1999))) shouldBe true }   // no venue's slot: no pick reads it
  }

  "the owner of a listing" should "be the stored film of the smallest id among those holding its slot, and none of none" in {
    val (a, b) = (StoredFilmRef(FilmId("a|2026"), Some(TmdbId(2))), StoredFilmRef(FilmId("b|2026"), Some(TmdbId(1))))
    StoredFilmRef.ownerOf(Set(b, a)) shouldBe Some(a)
    StoredFilmRef.ownerOf(Set(b)) shouldBe Some(b)
    thePoint { StoredFilmRef.ownerOf(Set.empty) shouldBe None }
  }
}

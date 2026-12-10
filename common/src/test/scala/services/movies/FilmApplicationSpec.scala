package services.movies

import models.SourceData
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class FilmApplicationSpec extends AnyFlatSpec with Matchers {

  private val row: ListedShowtimes = ListedShowtimes(Seq.empty, None)
  private val other = Map("a" -> row)

  private def stitch(stored: Map[String, ListedShowtimes], read: FilmRowsRead) =
    ScreeningsSplit.ReStitched(Map.empty, stored, read)

  "a film's screenings" should "go slot by slot when the stitch read could not see the whole film" in {
    ScreeningsSplit.filmApplication(other, stitch(Map.empty, read = FilmRowsRead.Unseen)) shouldBe FilmApplication.UpsertEach
  }

  it should "be replaced whole when the complete read differs" in {
    ScreeningsSplit.filmApplication(other, stitch(Map.empty, read = FilmRowsRead.Seen)) shouldBe FilmApplication.Replace
  }

  it should "be left alone when the complete read already holds them" in {
    ScreeningsSplit.filmApplication(other, stitch(other, read = FilmRowsRead.Seen)) shouldBe FilmApplication.Landed
  }

  "a film's slots" should "count as landed only when a read that saw the film equals the payload" in {
    val payload = Map("k" -> SourceData())
    SlotsRepository.landed(Some(payload), payload) shouldBe true
    SlotsRepository.landed(Some(Map.empty), payload) shouldBe false
    SlotsRepository.landed(None, Map.empty) shouldBe false
  }
}

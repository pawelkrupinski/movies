package clients.cinema_city

import clients.tools.FakeHttpFetch
import models.CinemaCityKinepolis
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.cinemas.pl.{CinemaCityClient, CinemaCityId}
import services.movies.SingleCountryNormalizer.titleNormalizer

import java.time.LocalDate

/** What a Cinema City listing offers beyond 2D/3D/IMAX and the version: the room's extras (4DX, ScreenX, Dolby Atmos,
 *  the Barco laser projector) ride an event's `attributeIds`, and a film's `videoLink` is its trailer. Read off the
 *  recorded 2026-06-08 listings of two venues and the Kinepolis fixture. */
class CinemaCityRoomExtrasSpec extends AnyFlatSpec with Matchers {

  private val corpus = new CinemaCityClient(new FakeHttpFetch("08-06-2026"), titles = titleNormalizer)

  private def formatsOf(venue: String, day: String, title: String): Set[List[String]] =
    corpus.fetchDay(CinemaCityId(venue), CinemaCityKinepolis, LocalDate.parse(day))
      .filter(_.movie.title == title).flatMap(_.showtimes).map(_.format).toSet

  "CinemaCityClient.fetchDay" should "badge a 4DX room's screening with 4DX" in {
    formatsOf("1094", "2026-06-27", "Minionki i straszydła") should contain(List("2D", "DUB", "4DX"))
  }

  it should "badge ScreenX and Dolby Atmos rooms' screenings" in {
    val supergirl = formatsOf("1067", "2026-06-26", "Supergirl")
    supergirl should contain(List("2D", "NAP", "ATMOS"))
    supergirl should contain(List("2D", "DUB", "SCREENX"))
    supergirl should contain(List("2D", "NAP", "SCREENX"))
  }

  it should "name no badge for the Barco laser projector (nearly every showtime has it) nor for a recliner seat" in {
    val kinepolis = new CinemaCityClient(new FakeHttpFetch("cinema-city-kinepolis"), titles = titleNormalizer)
      .fetch(CinemaCityId("1081"), CinemaCityKinepolis)
    kinepolis.flatMap(_.showtimes).count(_.format.contains("LASER")) shouldBe 0
    kinepolis.flatMap(_.showtimes).flatMap(_.format).toSet shouldBe Set("2D", "3D", "DUB", "NAP")
  }

  it should "read a film's trailer off its listing videoLink, before any film page is fetched" in {
    val kinepolis = new CinemaCityClient(new FakeHttpFetch("cinema-city-kinepolis"), titles = titleNormalizer)
      .fetch(CinemaCityId("1081"), CinemaCityKinepolis).map(cm => cm.movie.title -> cm).toMap
    kinepolis("Mortal Kombat II").trailerUrl shouldBe Some("https://www.youtube.com/watch?v=WHcGYSc64eY")
    kinepolis("Athiradi").trailerUrl shouldBe None
  }

  it should "give a Ukrainian dub (dubbed-lang-uk) its own DUB-UA token, never the Polish DUB" in {
    val supergirl = formatsOf("1069", "2026-06-27", "Supergirl")
    supergirl should contain(List("2D", "DUB-UA"))
    supergirl should contain(List("2D", "DUB"))
    supergirl.filter(_.contains("DUB-UA")).flatten should not contain "DUB"
  }
}

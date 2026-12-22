package controllers

import deploy.RepoFile
import models.{Helios, Movie, Showtime}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.{JsObject, Json}

import java.time.{LocalDate, LocalDateTime, LocalTime}

/** [[FilmTagPills.rows]] held to the vectors iOS's and Android's `FilmTagPills` tests read too
 *  (`test/resources/format-tag-pills.json`), so the three clients offer the same pill rows. The vectors' selections
 *  are held by `PageJsBehaviourSpec`, which drives the page's own filter. */
class FilmTagPillsSpec extends AnyFlatSpec with Matchers {

  private val table = Json.parse(RepoFile.read(RepoFile.locate("test/resources/format-tag-pills.json"))).as[JsObject]

  private val day = LocalDate.of(2026, 12, 22)

  private def film(formats: Seq[String]): FilmSchedule = {
    val slots = formats.zipWithIndex.map { (format, i) =>
      Showtime(LocalDateTime.of(day, LocalTime.of(10, i)), None, None, format.split(' ').filter(_.nonEmpty).toList)
    }
    FilmSchedules.of(Movie("Test movie", None), day, showings = Seq(day -> Seq(CinemaShowtimes(Helios, slots))))
  }

  "FilmTagPills" should "sort tokens into the kinds the shared vectors name, in their order" in {
    FilmTagPills.ScreenTokens shouldBe (table \ "screenTokens").as[Set[String]]
    FilmTagPills.AccessTokens shouldBe (table \ "accessTokens").as[Set[String]]
    FilmFormat.DimensionTokens shouldBe (table \ "dimensionTokens").as[Set[String]]
    TagKind.values.map(_.key).toList shouldBe (table \ "kindOrder").as[List[String]]
  }

  for (row <- (table \ "cases").as[Seq[JsObject]]) {
    val name = (row \ "name").as[String]
    it should s"offer the rows the shared vectors say: $name" in {
      val expected = (row \ "rows").as[Seq[JsObject]].map(r => ((r \ "kind").as[String], (r \ "tokens").as[List[String]]))
      FilmTagPills.rows(film((row \ "formats").as[Seq[String]])).map(r => (r.kind.key, r.tokens)) shouldBe expected
    }
  }
}

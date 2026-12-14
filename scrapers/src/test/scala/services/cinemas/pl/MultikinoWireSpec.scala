package services.cinemas.pl

import java.nio.file.{Files, Paths}

import scala.jdk.CollectionConverters.*

import clients.tools.FixtureFile
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*

/** Multikino's films wire DTOs: the recorded answer decodes, a film with every optional field missing still decodes, a mistyped
 *  field reads as absent, and a film without a title (or a group without sessions) fails the decode as the old reader did. */
class MultikinoWireSpec extends AnyFlatSpec with Matchers {
  private val Recorded = Files.walk(Paths.get("test/resources/fixtures/multikino")).iterator.asScala.filter(Files.isRegularFile(_)).toSeq
    .map(file => FixtureFile.read(file.toString))

  private def decode(films: JsValue*) = Json.obj("result" -> films).validate[Seq[MultikinoWire.Film]](using MultikinoWire.filmsReads)

  "MultikinoWire" should "decode every film of the recorded answer, with its sessions" in {
    val films = Recorded.flatMap(body => Json.parse(body).as[Seq[MultikinoWire.Film]](using MultikinoWire.filmsReads))
    films should not be empty
    films.flatMap(_.showingGroups).flatMap(_.sessions).flatMap(_.startTime) should not be empty
  }

  it should "decode a film carrying only a title" in {
    decode(Json.obj("filmTitle" -> "Solo")).get shouldBe Seq(MultikinoWire.Film("Solo", None, None, Nil, None, None, None, Nil, Nil, None, None, None, Nil, None, None))
  }

  it should "read a field of another type as absent" in {
    val film = decode(Json.obj("filmTitle" -> "Odd", "runningTime" -> "long", "genres" -> 3, "showingGroups" -> "none", "cast" -> 5, "certificate" -> "15")).get.head
    (film.runningTime, film.genres, film.showingGroups, film.cast, film.certificate) shouldBe ((None, Nil, Nil, Nil, None))
  }

  it should "refuse a film without a title, a group without sessions and an answer without a result list" in {
    decode(Json.obj()).isError shouldBe true
    decode(Json.obj("filmTitle" -> "A", "showingGroups" -> Json.arr(Json.obj()))).isError shouldBe true
    Json.obj("result" -> 1).validate[Seq[MultikinoWire.Film]](using MultikinoWire.filmsReads).isError shouldBe true
  }
}

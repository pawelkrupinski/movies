package controllers

import deploy.RepoFile
import models.{Helios, Movie, Showtime}
import play.api.libs.json.{JsObject, Json}

import java.time.{LocalDate, LocalDateTime, LocalTime}

/** What the specs holding a shared showtime-format vector file share: the file, and a one-cinema film whose slots carry
 *  a case's `formats` (space-joined, as the API sends them). `FilmFormatSpec` (format-token-strip.json) and
 *  `FilmTagPillsSpec` (format-tag-pills.json). */
object SlotFormatVectors {

  def table(name: String): JsObject = Json.parse(RepoFile.read(RepoFile.locate(s"test/resources/$name"))).as[JsObject]

  def film(formats: Seq[String], day: LocalDate): FilmSchedule = {
    val slots = formats.zipWithIndex.map { (format, i) =>
      Showtime(LocalDateTime.of(day, LocalTime.of(10, i)), None, None, format.split(' ').filter(_.nonEmpty).toList)
    }
    FilmSchedules.of(Movie("Test movie", None), day, showings = Seq(day -> Seq(CinemaShowtimes(Helios, slots))))
  }
}

package controllers

import models.Movie
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.mvc.Result

import java.time.LocalDate

import FilmDeepLinks.SlugHit.{Addressed, LiveNamesake}

/** What a film page's lookup finds decides, with no request or lookup: [[FilmPageAnswer]] over values. */
class FilmPageAnswerSpec extends AnyFlatSpec with Matchers {

  private given models.City = models.Warszawa
  private val Day = LocalDate.of(2026, 11, 30)
  private def film(slug: Option[String]) =
    FilmSchedules.of(Movie("Rose", runtimeMinutes = None, releaseYear = Some(2022), genres = Nil), Day, slug = slug)

  private def location(r: Result) = r.header.headers("Location")

  "FilmPageAnswer.bySlug" should "render a film reached by its own slug" in {
    val rose = film(Some("rose"))
    FilmPageAnswer.bySlug(Some(Addressed(rose)), "rose", "") shouldBe Right(rose)
  }

  it should "301 a stale slug onto the film's address, keeping the query" in {
    val Left(answer) = FilmPageAnswer.bySlug(Some(Addressed(film(Some("rose")))), "old-rose", "a=1"): @unchecked
    answer.header.status shouldBe 301
    location(answer) should endWith("rose?a=1")
  }

  it should "301 without a query when there is none" in {
    val Left(answer) = FilmPageAnswer.bySlug(Some(Addressed(film(Some("rose")))), "old-rose", ""): @unchecked
    location(answer) should not include "?"
  }

  it should "302 an address whose film ended here onto the namesake playing here, keeping the query" in {
    val Left(answer) = FilmPageAnswer.bySlug(Some(LiveNamesake(film(Some("rose-2022")))), "rose", "a=1"): @unchecked
    answer.header.status shouldBe 302
    location(answer) should endWith("/movie/rose-2022?a=1")
  }

  it should "404 a film that is not there" in {
    val Left(answer) = FilmPageAnswer.bySlug(None, "nope", ""): @unchecked
    answer.header.status shouldBe 404
  }

  "FilmPageAnswer.byTitle" should "301 a film with a slug onto it, and render one without" in {
    val Left(answer) = FilmPageAnswer.byTitle(Some(film(Some("rose"))), "Rose"): @unchecked
    answer.header.status shouldBe 301
    val bare = film(None).copy(slug = None)
    FilmPageAnswer.byTitle(Some(bare), "Rose") shouldBe Right(bare)
  }

  it should "404 a film that is not there" in {
    val Left(answer) = FilmPageAnswer.byTitle(None, "Nope"): @unchecked
    answer.header.status shouldBe 404
  }
}

package controllers

import models.Showtime
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.test.FakeRequest
import play.api.test.Helpers.*

/** THE PROPERTY behind the namesake case: whichever of a same-title pair has ended in a city, every film link
 *  our own pages and sitemap emit there lands on a live film's page, and so does the bare slug the pair shares
 *  -- as a search index or a shared link kept it from when it was the other film's. Prod,
 *  2026-12: `/zgorzelec/movie/holiday` (no referer, from outside the site) rendered a 2026 "Holiday" playing
 *  only in Częstochowa, empty, because the newest of the pair holds the bare slug ([[services.readmodel.FilmSlugs]])
 *  and took it over from "The Holiday" (2006), live in 94 cities as `holiday-2006`. */
class NamesakeLinksSpec extends AnyFlatSpec with Matchers {
  private val city   = "poznan"
  private val title  = "Pada śnieg"
  private def row(year: Int, live: Boolean) = {
    val (t, y, record) = TestCityControllers.showing(title, Some(year))
    val at             = if live then TestCityControllers.now.plusHours(2) else TestCityControllers.now.minusDays(2)
    (t, y, record.copy(data = record.data.view.mapValues(_.copy(showtimes = Seq(Showtime(at, bookingUrl = None)))).toMap))
  }

  /** A path answered: its status and, for a redirect, where it points. */
  private def answer(ctl: TestCityControllers, path: String) = {
    val slug   = path.stripPrefix(s"/$city/movie/")
    val result = ctl.filmPage.filmBySlug(city, slug).apply(FakeRequest(GET, path))
    (status(result), redirectLocation(result))
  }

  /** The film links of the city's listing and of the sitemap, as paths. */
  private def emitted(ctl: TestCityControllers): Set[String] = {
    val FilmPath = s"""/$city/movie/[a-z0-9-]+""".r // a slug's alphabet: the listing's script holds a `/movie/*` pattern
    val listing  = contentAsString(ctl.movie.index(city).apply(FakeRequest(GET, s"/$city/")))
    val sitemap  = contentAsString(ctl.crawler.sitemap.apply(FakeRequest(GET, "/sitemap.xml")))
    (FilmPath.findAllIn(listing) ++ FilmPath.findAllIn(sitemap)).toSet
  }

  private val arrangements = Seq(
    "the older ended, the newer live" -> Seq(row(2025, live = false), row(2026, live = true)),
    "the newer ended, the older live" -> Seq(row(2025, live = true), row(2026, live = false)),
    "both live"                       -> Seq(row(2025, live = true), row(2026, live = true)))

  arrangements.foreach { case (name, rows) =>
    s"a same-title pair, $name," should "emit only links that render a live film, and send its shared bare slug to one" in {
      val ctl       = TestCityControllers.build(rows)
      val slugs     = ctl.readModel.filmSlugs
      val ids       = ctl.readModel.allMovies().map(_._id)
      val liveIds   = ctl.readModel.allMovies().filter(m => rows.exists { case (_, y, r) => y == m.releaseYear && r.data.values.exists(_.showtimes.exists(_.dateTime.isAfter(TestCityControllers.now))) }).map(_._id)
      val livePaths = liveIds.flatMap(slugs.slugFor).map(s => s"/$city/movie/$s").toSet
      liveIds should not be empty

      val links = emitted(ctl)
      links shouldBe livePaths
      links.foreach(path => answer(ctl, path) shouldBe (OK, None))

      // The title's bare slug is the one address a same-title pair shares (and the one that moves when a newer
      // namesake arrives): from anywhere, it lands on a film live here. A year-qualified address names its one film,
      // and renders it, ended or not.
      val bare   = s"/$city/movie/pada-snieg"
      val landed = answer(ctl, bare) match {
        case (OK, None)              => bare
        case (FOUND, Some(location)) => location
        case other                   => fail(s"$bare answered $other")
      }
      livePaths should contain(landed)
      ids.flatMap(slugs.slugFor).filter(_ != "pada-snieg").foreach(own => answer(ctl, s"/$city/movie/$own") shouldBe (OK, None))
    }
  }
}

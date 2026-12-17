package services.sharecards

import models.{CardId, ScreeningId}

import models.Country
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import ShareCardTestKit.*
import tools.ThePoint.thePoint

/** The pages a re-scrape asks Facebook to fetch again: the film's page in each city it screens in. */
class FilmPageUrlsSpec extends AnyFlatSpec with Matchers {

  "A film's pages" should "be its page in each city it screens in" in {
    val rig = new Rig
    val movie = film()
    rig.readModel.upsertMovie(movie)
    rig.readModel.upsertScreening(screening(movie._id, "poznan"))
    rig.readModel.upsertScreening(screening(movie._id, "wroclaw"))
    thePoint {
      new FilmPageUrls(rig.readModel, Country.default, rig.clock)(movie._id) shouldBe
        Seq("https://kinowo.net/poznan/movie/diuna", "https://kinowo.net/wroclaw/movie/diuna")
    }
  }

  // The page list comes from the read model. A read that failed produced no pages, so "no
  // request failed" held and a re-scrape that never ran was reported done.
  it should "throw, not come back empty, when the read model could not be read" in {
    thePoint {
      Seq(false, true).foreach { screeningsReadable =>
        val readModel = new services.readmodel.UnreadableReadModelRepository
        readModel.failingReads.set(false)
        val rig   = new Rig(readModel = readModel)
        val movie = film()
        readModel.upsertMovie(movie); readModel.upsertScreening(screening(movie._id))
        val pages = new FilmPageUrls(readModel, Country.default, rig.clock)
        readModel.failingReads.set(true)
        readModel.screeningsReadable.set(screeningsReadable)   // true: only web_movies (the slugs) is unreadable
        withClue(s"screeningsReadable=$screeningsReadable: ") {
          an[Exception] should be thrownBy pages(movie._id)
        }
      }
    }
  }

  // A burst of re-scrapes (a template change re-draws every recent film) expands one film after
  // another. Each read the page list off a scan of the WHOLE of web_screenings — hundreds of
  // thousands of ids in the US — to keep the few rows filed under one film.
  it should "come from the film's own screenings, never a scan of the whole of web_screenings" in {
    val readModel = new services.readmodel.InMemoryReadModelRepository {
      override def findAllScreeningRefsChecked(): tools.ReadOutcome[Seq[services.readmodel.ScreeningRef]] =
        fail("a re-scrape scanned every screening in the read model for one film's pages")
    }
    val rig   = new Rig(readModel = readModel)
    val movie = film()
    readModel.upsertMovie(movie)
    readModel.upsertScreening(screening(movie._id, "poznan"))
    readModel.upsertScreening(screening(movie._id, "wroclaw"))
    thePoint {
      new FilmPageUrls(readModel, Country.default, rig.clock)(movie._id) shouldBe
        Seq("https://kinowo.net/poznan/movie/diuna", "https://kinowo.net/wroclaw/movie/diuna")
    }
  }

  it should "share one read of the film slugs across a burst, and read again for a film they lack" in {
    val rig = new Rig
    val first  = film()
    val second = film(id = "fsecond", title = "Oppenheimer")
    rig.readModel.upsertMovie(first); rig.readModel.upsertScreening(screening(first._id))
    val pages  = new FilmPageUrls(rig.readModel, Country.default, rig.clock)
    val before = rig.readModel.findAllMoviesCalls.get
    pages(first._id); pages(first._id)
    rig.readModel.findAllMoviesCalls.get - before shouldBe 1

    rig.readModel.upsertMovie(second); rig.readModel.upsertScreening(screening(second._id))
    thePoint {
      pages(second._id) shouldBe Seq("https://kinowo.net/poznan/movie/oppenheimer")   // new since: read again
      rig.readModel.findAllMoviesCalls.get - before shouldBe 2
    }
  }

  // A re-scrape fires a delay after the render; a film retired in between screens nowhere, so it
  // has no page to refresh — and the slug read it skipped was the whole of web_movies, once per
  // such film, since a film the read lacks re-reads.
  it should "read no film slugs for a film that screens nowhere" in {
    val rig     = new Rig
    val retired = film()
    rig.readModel.upsertMovie(retired)
    val before = rig.readModel.findAllMoviesCalls.get
    thePoint {
      new FilmPageUrls(rig.readModel, Country.default, rig.clock)(retired._id) shouldBe empty
      rig.readModel.findAllMoviesCalls.get - before shouldBe 0
    }
  }

  "FilmPageUrls.citiesScreening" should "name the country's cities among the screenings' ids, and none for no screening" in {
    thePoint {
      FilmPageUrls.citiesScreening(Country.default, CardId("m1"), Seq(ScreeningId("m1|poznan|a"), ScreeningId("m1|poznan|b"), ScreeningId("m1|wroclaw|c"), ScreeningId("m1|nowhere|d"))).map(_.slug) should contain theSameElementsAs Seq("poznan", "wroclaw")
      FilmPageUrls.citiesScreening(Country.default, CardId("m1"), Nil) shouldBe Nil
    }
  }

  "FilmPageUrls.urls" should "give each city's page sorted, and none without a slug" in {
    val cities = FilmPageUrls.citiesScreening(Country.default, CardId("m1"), Seq(ScreeningId("m1|wroclaw|c"), ScreeningId("m1|poznan|a")))
    thePoint {
      FilmPageUrls.urls(cities, Some("diuna")) shouldBe Seq("https://kinowo.net/poznan/movie/diuna", "https://kinowo.net/wroclaw/movie/diuna")
      FilmPageUrls.urls(cities, None) shouldBe Nil
    }
  }
}

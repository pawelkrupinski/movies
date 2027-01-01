package services.movies

import _root_.integration.{MongoMovieStores, StoredAnora}
import models.{CacheKey, FilmId, Multikino}
import modules.moviestore.MongoMovies
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.SpecClock.given

/** The keyed reads of a real split store: many films by id in one read (each id answered by itself, the absent
 *  one as absent rather than failing its neighbours), and one film by the key it is stored under. */
class MongoMovieReadsIntegrationSpec extends AnyFlatSpec with Matchers with tools.IntegrationMongoSuite {

  "findManyChecked" should "answer each id by itself: the stored film as found, an unknown id as absent" in {
    tools.IsolatedMongoDatabase.withDatabase(mongoTarget, "movie-reads-many") { db =>
      val repository = MongoMovies.repository(MongoMovieStores.splitSources(db, _root_.tools.SpecClock.Pinned))
      val stored     = StoredAnora.in(repository)
      val unknown    = FilmId("no-such-film")

      val answers = repository.findManyChecked(Seq(stored, unknown))

      answers.map(_.answered.map(_.id)) shouldBe Seq(Some(stored), None)
      answers.head.answered.get.record.data(Multikino).filmUrl shouldBe Some("https://mk/anora")
    }
  }

  "findByKeyChecked" should "read the film back by the key it is stored under, and answer absent for another" in {
    tools.IsolatedMongoDatabase.withDatabase(mongoTarget, "movie-reads-key") { db =>
      val repository = MongoMovies.repository(MongoMovieStores.splitSources(db, _root_.tools.SpecClock.Pinned))
      val stored     = StoredAnora.in(repository)
      val key        = CacheKey("Anora", Some(2024), _.toLowerCase(java.util.Locale.ROOT))

      repository.findByKeyChecked(key).answered.map(_.id) shouldBe Some(stored)
      repository.findByKeyChecked(CacheKey("Nomadland", Some(2020), _.toLowerCase(java.util.Locale.ROOT))).answered shouldBe None
    }
  }
}

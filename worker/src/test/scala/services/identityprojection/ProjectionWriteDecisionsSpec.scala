package services.identityprojection

import java.time.LocalDateTime

import models.{FilmId, ImdbId, KinoApollo, KinoMuza, MovieRecord, Multikino, Rialto, Showtime, Source, SourceData, StoredMovieRecord, TmdbId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.identity.ProjectedFilm
import services.movies.SingleCountryNormalizer.titleNormalizer

/** What a projection's write decides before it touches the store: the films it announces as newly identified, those that
 *  can be written side by side, and what it says of a venue slot a build from rows gave otherwise. */
class ProjectionWriteDecisionsSpec extends AnyFlatSpec with Matchers {
  private def film(id: String, record: MovieRecord, key: String = "k") = ProjectedFilm(FilmId(id), 1L, id, Some(2020), key, record, Nil)
  private def stored(id: String, record: MovieRecord, title: String = "T") = StoredMovieRecord(title, Some(2020), record, FilmId(id))

  private val whole = MovieRecord(tmdbId = Some(TmdbId(1)), data = Map(models.Tmdb -> SourceData()), imdbId = Some(ImdbId("tt1")))

  "A film newly identified" should "be announced once its TMDB answer is whole and its TMDB or IMDb id moved, or it is new" in {
    val before = Map(FilmId("same") -> stored("same", whole), FilmId("tmdb") -> stored("tmdb", whole), FilmId("imdb") -> stored("imdb", whole),
      FilmId("owed") -> stored("owed", whole.copy(data = Map.empty)))
    val changed = Seq(film("same", whole), film("tmdb", whole.copy(tmdbId = Some(TmdbId(2)))), film("imdb", whole.copy(imdbId = Some(ImdbId("tt2")))),
      film("owed", whole), film("new", whole), film("incomplete", whole.copy(data = Map.empty)))
    ProjectionWrite.identified(changed, before).map(_.id.value) shouldBe Seq("tmdb", "imdb", "owed", "new")
  }

  "The films that can be written side by side" should "be the new ones under a key and a TMDB id nothing else holds or takes" in {
    def at(tmdb: Int) = MovieRecord(tmdbId = Some(TmdbId(tmdb)))
    val planned = Seq(film("stored", at(1), "k-stored"), film("held-key", at(2), "k-held"), film("held-tmdb", at(3), "k-3"),
      film("twin-a", at(4), "k-twin"), film("twin-b", at(5), "k-twin"), film("same-tmdb-a", at(6), "k-6a"), film("same-tmdb-b", at(6), "k-6b"),
      film("free", at(7), "k-free"), film("no-tmdb", MovieRecord(), "k-none"))
    val held = Seq(stored("stored", at(1)), stored("other", at(2)), stored("holder", at(3)))
    ProjectionWrite.independent(planned, planned, held, titleNormalizer).map(_.value).toSet shouldBe Set("free", "no-tmdb")
  }

  "A venue slot a build from its rows gave otherwise" should "be named by its source and the fields it differs in, the first three sources only" in {
    def slot(title: String, showtimes: Seq[Showtime] = Nil) = SourceData(title = Some(title), showtimes = showtimes)
    val night = Showtime(LocalDateTime.of(2026, 6, 7, 18, 0), None)
    def record(slots: (Source, SourceData)*) = MovieRecord(data = slots.toMap)
    ProjectionWrite.rebuilt(record(KinoMuza -> slot("a")), record(KinoMuza -> slot("b"))) shouldBe "KinoMuza: title"
    ProjectionWrite.rebuilt(record(KinoMuza -> slot("a")), record(KinoMuza -> slot("b", Seq(night)))) shouldBe "KinoMuza: title showtimes"
    ProjectionWrite.rebuilt(record(KinoMuza -> slot("a"), Rialto -> slot("same")), record(KinoMuza -> slot("a"), Rialto -> slot("same"))) shouldBe ""
    val three = Seq[Source](KinoApollo, KinoMuza, Rialto)
    ProjectionWrite.rebuilt(record(three.map(_ -> slot("a"))*), record(three.map(_ -> slot("b"))*)) shouldBe
      "KinoApollo: title; KinoMuza: title; Rialto: title"
    ProjectionWrite.rebuilt(record((three :+ Multikino).map(_ -> slot("a"))*), record((three :+ Multikino).map(_ -> slot("b"))*)) shouldBe
      "KinoApollo: title; KinoMuza: title; Multikino: title; +1 slots"
  }
}

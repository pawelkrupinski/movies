package services.tmdb

import models.TmdbId
import services.identity.vocabulary.Hit

/** The TMDB store's own writes, as its fills make them, for a spec outside `services` (the drift harness's in `scripts`):
 *  a search's films filed, and a film's record. */
object TmdbStoreWrites {
  /** The search `id` (`TmdbStore.questionId`) filed as finding `films`. */
  def search(store: TmdbStore, id: String, films: Seq[Hit]): Unit = store.question(id, films)
  /** The film `id`'s record filed as released in `year`, titled `title` if given. */
  def film(store: TmdbStore, id: Int, year: Int, title: Option[String] = None): Unit =
    store.filmPartial(TmdbId(id), TmdbStore.Partial.Local,
      play.api.libs.json.Json.obj("id" -> id, "release_date" -> s"$year-01-01") ++ title.fold(play.api.libs.json.Json.obj())(t => play.api.libs.json.Json.obj("title" -> t)))
}

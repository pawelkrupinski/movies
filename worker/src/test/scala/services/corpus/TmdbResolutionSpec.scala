package services.corpus

import clients.TmdbClient
import models.{ImdbId, MovieRecord, Source, SourceData, TitleSearch, Tmdb, TmdbId, WikidataId}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import java.util.Locale

/** [[TmdbResolution.resolved]] builds a record from what TMDB answered and the row alone: it holds no client, so nothing it does can
 *  ask TMDB, and a row that is another film by the time the record is built takes none of the answered film's ratings. */
class TmdbResolutionSpec extends AnyFlatSpec with Matchers {
  private val polish = Locale.forLanguageTag("pl-PL")

  private def fetched(tmdbId: Int, imdbId: Option[String]) = TmdbResolution.Fetched(
    TmdbId(tmdbId), TmdbClient.ExternalIds(imdbId.map(ImdbId(_)), None),
    TmdbClient.FullDetails(Some("Film"), None, Some("Opis"), Nil, Nil, Some(100), Some(2026), Nil, Nil, None),
    englishTitle  = Some("The Film"),
    titleSearches = Seq(TitleSearch("film", Some(1), 0)))

  private val rated = MovieRecord(tmdbId = Some(TmdbId(1)), imdbId = Some(ImdbId("tt0")), imdbRating = Some(8.0), metascore = Some(81),
    data = Map[Source, SourceData](Tmdb -> SourceData(title = Some("Old"))))

  "resolved" should "carry the ratings of the same film forward and take the fetched details" in {
    val built = TmdbResolution.resolved(fetched(1, None), rated, polish)
    built.imdbRating shouldBe Some(8.0)
    built.imdbId shouldBe Some(ImdbId("tt0"))                       // TMDB momentarily dropped it
    built.data(Tmdb).title shouldBe Some("Film")
    built.data(Tmdb).englishTitle shouldBe Some("The Film")
    built.data(Tmdb).language shouldBe Some("pl-PL")
  }

  it should "give a row that is another film than the one fetched for none of that row's ratings or ids" in {
    val built = TmdbResolution.resolved(fetched(2, None), rated, polish)   // the row was re-resolved to film 1 meanwhile
    built.tmdbId shouldBe Some(TmdbId(2))
    (built.imdbRating, built.metascore, built.imdbId) shouldBe ((None, None, None))
  }

  "answeredIds" should "apply nothing when TMDB did not answer, and fall back to the row's ids when it has no such film" in {
    val row = MovieRecord(imdbId = Some(ImdbId("tt9")), wikidataId = Some(WikidataId("Q9")))
    TmdbResolution.answeredIds(scala.util.Failure(new java.io.IOException("down")), row) shouldBe None
    TmdbResolution.answeredIds(scala.util.Failure(new java.io.FileNotFoundException("404")), row) shouldBe Some(TmdbClient.ExternalIds(Some(ImdbId("tt9")), Some(WikidataId("Q9"))))
    TmdbResolution.answeredIds(scala.util.Success(TmdbClient.ExternalIds(None, None)), row) shouldBe Some(TmdbClient.ExternalIds(None, None))
  }

  "carriedSearches" should "keep what the slot measured for the same film and nothing for another" in {
    val measured = Seq(TitleSearch("film", Some(1), 0))
    val row = MovieRecord(tmdbId = Some(TmdbId(1)), data = Map[Source, SourceData](Tmdb -> SourceData(titleSearches = measured)))
    TmdbResolution.carriedSearches(row, TmdbId(1)) shouldBe measured
    TmdbResolution.carriedSearches(row, TmdbId(2)) shouldBe Nil
    TmdbResolution.carriedSearches(MovieRecord(), TmdbId(2)) shouldBe Nil
  }
}

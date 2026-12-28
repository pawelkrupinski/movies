package controllers

import deploy.RepoFile
import models.MovieRecord
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.{JsObject, Json}

/** The weighted rating the server sends as each card's sort key (`MovieRecord.weightedRating`), held to the
 *  `weighted` of the films in `test/resources/film-listing.json`, which iOS and Android compute from the same
 *  ratings: the three clients rank the same films the same way. */
class FilmListingVectorsSpec extends AnyFlatSpec with Matchers {

  private val vectors = Json.parse(RepoFile.read(RepoFile.locate("test/resources/film-listing.json"))).as[JsObject]

  "MovieRecord.weightedRating" should "be the weighted rating of every film of the shared vectors" in {
    val films = (vectors \ "cases").as[Seq[JsObject]].flatMap(c => (c \ "films").as[Seq[JsObject]]).filter(f => (f \ "weighted").isDefined)
    films should not be empty
    for film <- films do {
      val ratings = (film \ "ratings").asOpt[JsObject].getOrElse(Json.obj())
      val record  = MovieRecord(
        imdbRating     = (ratings \ "imdb").asOpt[Double],
        filmwebRating  = (ratings \ "filmweb").asOpt[Double],
        metascore      = (ratings \ "metascore").asOpt[Int],
        rottenTomatoes = (ratings \ "rottenTomatoes").asOpt[Int])
      withClue(s"${(film \ "title").as[String]}: ") { record.weightedRating shouldBe (film \ "weighted").as[Double] +- 1e-9 }
    }
  }
}

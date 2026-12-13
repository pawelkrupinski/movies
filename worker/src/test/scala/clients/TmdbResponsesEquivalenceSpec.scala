package clients

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.{JsValue, Json}
import _root_.tools.Equivalence

import java.nio.file.{Files, Path, Paths}
import java.util.Locale
import scala.jdk.CollectionConverters.*
import scala.util.Try

/**
 * The DTO rewrite of [[TmdbResponses]] reads every recorded TMDB body exactly as the hand-lookup original did
 * ([[TmdbResponsesFrozen]]): every parser over every body, rendered line for line. Delete this, the frozen copy, once landed.
 */
class TmdbResponsesEquivalenceSpec extends AnyFlatSpec with Matchers {

  private val Fixtures = Paths.get("test", "resources", "fixtures")

  private def recordedBodies: Seq[Path] =
    Using.files(Fixtures).filter(p => p.toString.contains("themoviedb") || p.toString.contains("/tmdb/"))

  private object Using {
    def files(root: Path): Seq[Path] = {
      val stream = Files.walk(root)
      try stream.iterator().asScala.filter(Files.isRegularFile(_)).toVector.sorted finally stream.close()
    }
  }

  /** Odd shapes no recording holds: wrong types, nulls, non-objects. */
  private val Odd = Seq(
    """{"results":[{"id":"7","title":5,"popularity":"x","release_date":3},{"id":8,"title":"T"},3,null,[]],"total_pages":"2"}""",
    """{"results":{"id":1},"movie_results":7,"crew":"x","changes":[{"key":1,"items":[{"value":"s","original_value":null}]},
      {"key":"k","items":[{"iso_639_1":"","value":{"job":4,"person_id":"9","department":"D"},"original_value":{"job":"Director","person_id":9,"department":"Directing"}}]}]}""",
    """{"title":null,"credits":{"crew":[{"job":"Director","name":"","original_name":"N"}],"cast":[{"order":"1","name":"A"},{"name":"B","order":0}]},
      "release_dates":{"results":[{"iso_3166_1":"PL","release_dates":[{"certification":" "},{"certification":" 16 "}]}]},
      "alternative_titles":{"titles":[{"iso_3166_1":"US","type":"x","title":"a"},{"iso_3166_1":"US","title":"b"}]},"genres":[{"name":"Drama"},{"id":1}],"runtime":-3}""",
    "[]", "7", "null", "{}")

  private val Pl = Locale.of("pl", "PL")
  private val Gb = Locale.of("en", "GB")

  private def both(body: String)(frozen: Boolean): Seq[String] = {
    def run[A](name: String)(f: => A): String = s"$name ${Try(f).fold(e => s"threw ${e.getClass.getSimpleName}", _.toString)}"
    val parsed: Option[JsValue] = Try(Json.parse(body)).toOption
    if (frozen)
      Seq(run("popularFirst")(TmdbResponsesFrozen.popularFirst(body)), run("ranked")(TmdbResponsesFrozen.rankedResults(body)),
        run("people")(TmdbResponsesFrozen.personCandidates(body)), run("changed")(TmdbResponsesFrozen.changedIds(body)),
        run("edits")(TmdbResponsesFrozen.movieEdits(body)), run("creditsD")(TmdbResponsesFrozen.creditsIn(body, "Directing")),
        run("creditsW")(TmdbResponsesFrozen.creditsIn(body, "Writing")), run("find")(TmdbResponsesFrozen.findMovieResults(body)),
        run("posters")(TmdbResponsesFrozen.posters(body)),
        run("details")(parsed.map(TmdbResponsesFrozen.details)),
        run("fullPl")(parsed.map(TmdbResponsesFrozen.fullDetails(_, Pl, None))),
        run("fullGb")(parsed.map(TmdbResponsesFrozen.fullDetails(_, Gb, Some("p")))),
        run("cert")(parsed.map(TmdbResponsesFrozen.certificationFor(_, "GB"))),
        run("certPl")(parsed.map(TmdbResponsesFrozen.certificationFor(_, "PL"))))
    else
      Seq(run("popularFirst")(TmdbResponses.popularFirst(body)), run("ranked")(TmdbResponses.rankedResults(body)),
        run("people")(TmdbResponses.personCandidates(body)), run("changed")(TmdbResponses.changedIds(body)),
        run("edits")(TmdbResponses.movieEdits(body)), run("creditsD")(TmdbResponses.creditsIn(body, "Directing")),
        run("creditsW")(TmdbResponses.creditsIn(body, "Writing")), run("find")(TmdbResponses.findMovieResults(body)),
        run("posters")(TmdbResponses.posters(body)),
        run("details")(parsed.map(TmdbResponses.details)),
        run("fullPl")(parsed.map(TmdbResponses.fullDetails(_, Pl, None))),
        run("fullGb")(parsed.map(TmdbResponses.fullDetails(_, Gb, Some("p")))),
        run("cert")(parsed.map(TmdbResponses.certificationFor(_, "GB"))),
        run("certPl")(parsed.map(TmdbResponses.certificationFor(_, "PL"))))
  }

  "TmdbResponses" should "read every recorded TMDB body and every odd shape as the hand-lookup original did" in {
    val recorded = recordedBodies.map(p => p.toString -> Files.readString(p))
    val corpus = recorded ++ Odd.zipWithIndex.map { case (b, i) => s"odd-$i" -> b }
    val verdict = Equivalence.assertEquivalent(corpus, (i: (String, String)) => both(i._2)(frozen = true),
      (i: (String, String)) => both(i._2)(frozen = false), minimum = 500, show = _._1)
    info(s"${verdict.compared} bodies compared, ${verdict.distinct} distinct readings")
  }
}

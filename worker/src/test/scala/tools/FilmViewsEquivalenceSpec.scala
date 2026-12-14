package tools

import clients.{TmdbResponses, TmdbWire}
import clients.TmdbWire.given
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*
import services.identity.measures.{TmdbFilmRecord, TmdbFilmRecordWire}
import services.identity.measures.TmdbFilmRecordWire.given
import services.lookupfill.{TmdbMinimalWire, TmdbNormalizer}
import services.lookupfill.TmdbMinimalWire.given

import java.nio.file.{Files, Path, Paths}
import java.util.Locale
import scala.jdk.CollectionConverters.*
import scala.util.Try

/** PROOF (deleted once run): a film body read through `JsonBodies` (the normalizer's `decodedAlongside`, then each later
 *  reader's `decoded`) gives, for its three readers, what the old JsValue readers gave over the same parsed tree, over every
 *  recorded TMDB film response and each of its top-level fields removed and mistyped. */
class FilmViewsEquivalenceSpec extends AnyFlatSpec with Matchers {
  private val pl = Locale.forLanguageTag("pl-PL")

  private def old(js: JsValue) = Seq(
    Try(TmdbResponses.details(js.as[TmdbWire.Movie])), Try(TmdbResponses.fullDetails(js.as[TmdbWire.Movie], pl, None)),
    Try(TmdbFilmRecord.parse(Seq(js))), Try(TmdbFilmRecord.cast(Seq(js))), Try(TmdbFilmRecord.overview(Seq(js))),
    Try(TmdbNormalizer.minimal(js.as[TmdbMinimalWire.Body]))).map(_.toString)

  private def shared(body: String) = {
    val bodies  = new JsonBodies
    val minimal = Try(bodies.decodedAlongside[TmdbMinimalWire.Body](body, Seq(JsonBodies.View.of[TmdbWire.Movie], JsonBodies.View.of[TmdbFilmRecordWire.Answer])))
    val movie   = Try(bodies.decoded[TmdbWire.Movie](body))                       // the client's next reader takes the left decode
    val answer  = Try(bodies.decoded[TmdbFilmRecordWire.Answer](body))            // the entry is cleared: this one decodes for itself
    Seq(movie.map(TmdbResponses.details), movie.map(TmdbResponses.fullDetails(_, pl, None)), answer.map(a => TmdbFilmRecord.parseDecoded(Seq(a))),
      answer.map(a => TmdbFilmRecord.castDecoded(Seq(a))), answer.map(a => TmdbFilmRecord.overviewDecoded(Seq(a))), minimal.map(TmdbNormalizer.minimal)).map(_.toString)
  }

  "shared bodies" should "give every reader what the JsValue readers gave, over every recorded film response and its mutations" in {
    val files: Seq[Path] = Files.walk(Paths.get("test/resources/fixtures")).iterator.asScala
      .filter(p => Files.isRegularFile(p) && p.toString.contains("api.themoviedb.org/3/movie/")).toSeq
    var bodies, mismatches, mutations = 0
    files.foreach { file =>
      val body = Files.readString(file)
      val mutated: Seq[String] = Try(Json.parse(body)).toOption.collect { case o: JsObject =>
        o.keys.toSeq.flatMap(k => Seq(Json.stringify(o - k), Json.stringify(o + (k -> JsNumber(7))), Json.stringify(o + (k -> JsString("x")))))
      }.getOrElse(Nil)
      (body +: mutated).foreach { b =>
        Try(Json.parse(b)).toOption.foreach { js =>
          bodies += 1
          if (b ne body) mutations += 1
          if (old(js) != shared(b)) { mismatches += 1; info(s"MISMATCH ${file.getFileName}") }
        }
      }
    }
    info(s"PROOF files=${files.size} bodies=$bodies (mutations $mutations) mismatches=$mismatches")
    files should not be empty
    mismatches shouldBe 0
  }
}

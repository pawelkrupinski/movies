package services.enrichment

import _root_.tools.{Equivalence, JsonText}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*
import services.enrichment.scraping.RottenTomatoesScorecard
import services.facebook.FacebookScrape

import java.nio.file.{Files, Path, Paths}
import scala.jdk.CollectionConverters.*
import scala.util.Try

/**
 * The DTO rewrite of the OMDb, Cinemeta, Facebook-error and Rotten Tomatoes scorecard readers reads every recorded body
 * exactly as the hand lookups did ([[WireBatchOneFrozen]]): each recorded body, and every body made from one by replacing
 * any one value with a null, a number, a string, an array or an object. Delete this and the frozen copy once landed.
 */
class WireBatchOneEquivalenceSpec extends AnyFlatSpec with Matchers {

  private val Fixtures = Paths.get("test", "resources", "fixtures")
  private val Facebook = Paths.get("worker", "src", "test", "resources", "fixtures", "facebook-graph")

  private def files(root: Path): Seq[Path] = {
    val stream = Files.walk(root)
    try stream.iterator().asScala.filter(Files.isRegularFile(_)).toVector.sorted finally stream.close()
  }

  private val Replacements: Seq[JsValue] = Seq(JsNull, JsNumber(7), JsString("tt1"), JsString(" 12 "), Json.arr(), Json.obj("a" -> 1), JsTrue)

  /** `js` itself and every body made by replacing one value of it, at any depth. */
  private def mutations(js: JsValue): Seq[JsValue] = {
    def go(v: JsValue): Seq[JsValue] = Replacements ++ (v match {
      case JsObject(fields) => fields.toSeq.flatMap { case (k, child) => go(child).map(m => JsObject(fields.toSeq.map(f => if (f._1 == k) k -> m else f))) }
      case JsArray(items)   => items.zipWithIndex.flatMap { case (child, i) => go(child).map(m => JsArray(items.updated(i, m))) }
      case _                => Nil
    })
    js +: go(js)
  }

  private def corpusOf(paths: Seq[Path]): Seq[String] =
    paths.map(Files.readString(_)).flatMap(text => JsonText.parsed(text).toSeq.flatMap(mutations).map(Json.stringify) :+ text)

  private def run(name: String)(f: => Any): String = s"$name ${Try(f).fold(e => s"threw ${e.getClass.getSimpleName}", _.toString)}"
  private def outcome(o: _root_.tools.ReadOutcome[?]): String = o.toString

  private def omdb(body: String)(frozen: Boolean): Seq[String] = {
    val obj = JsonText.parsed(body).collect { case o: JsObject => o }
    val js  = JsonText.parsed(body)
    if (frozen)
      Seq(run("search")(obj.map(WireBatchOneFrozen.searchedImdbIds)), run("answer")(obj.map(o => outcome(WireBatchOneFrozen.answer("u", o)))),
        run("candidate")(js.map(WireBatchOneFrozen.candidateFrom)))
    else
      Seq(run("search")(obj.map(OMDbClient.searchedImdbIds)), run("answer")(obj.map(o => outcome(OMDbClient.answer("u", o)))),
        run("candidate")(js.map(OMDbClient.candidateFrom)))
  }

  private def cinemeta(body: String)(frozen: Boolean): Seq[String] = {
    val obj = JsonText.parsed(body).collect { case o: JsObject => o }
    if (frozen)
      Seq(run("metas")(obj.map(o => WireBatchOneFrozen.metas(o) match {
        case _root_.tools.ReadOutcome.Answered(ms) => ms.map(m => WireBatchOneFrozen.candidate(m).map(c => (c.imdbId, c.name, c.year)))
        case other                                 => outcome(other).replace("u", "")
      })))
    else
      Seq(run("metas")(obj.map(o => CinemetaClient.metasOf("u", o) match {
        case _root_.tools.ReadOutcome.Answered(ms) => ms.map(m => CinemetaClient.candidate(m).map(c => (c.imdbId, c.name, c.year)))
        case other                                 => outcome(other).replace("u", "")
      })))
  }

  private def graphError(body: String)(frozen: Boolean): Seq[String] =
    if (frozen) Seq(run("error")(WireBatchOneFrozen.graphError(body)),
      run("of")(Seq(200, 400, 429, 503).map(FacebookScrape.of(_, body))))
    else Seq(run("error")(FacebookScrape.errorOf(body)), run("of")(Seq(200, 400, 429, 503).map(FacebookScrape.of(_, body))))

  private def scorecard(body: String)(frozen: Boolean): Seq[String] =
    Seq(run("score")(if (frozen) WireBatchOneFrozen.criticsScore(body) else RottenTomatoesScorecard.scoreIn(body)))

  private def prove[I](name: String, corpus: Seq[String], reading: String => Boolean => Seq[String], minimum: Int): Unit = {
    val verdict = Equivalence.assertEquivalent(corpus, (b: String) => reading(b)(true), (b: String) => reading(b)(false), minimum = minimum, show = _.take(120))
    info(s"$name: ${verdict.compared} bodies compared, ${verdict.distinct} distinct readings")
  }

  "OmdbWire" should "read every recorded OMDb body, and every one-value mutation of it, as the hand lookups did" in {
    prove("omdb", corpusOf(files(Fixtures.resolve("omdb"))), omdb, 300)
  }

  "CinemetaWire" should "read every recorded Cinemeta body, and every one-value mutation of it, as the hand lookups did" in {
    prove("cinemeta", corpusOf(files(Fixtures.resolve("cinemeta"))), cinemeta, 100)
  }

  "GraphErrorWire" should "read every recorded Graph error body, and every one-value mutation of it, as the hand lookups did" in {
    prove("graph error", corpusOf(files(Facebook)) ++ Seq("", "<html>", "[]", "null", """{"error":"x"}"""), graphError, 40)
  }

  "ScorecardWire" should "read every recorded scorecard island, and every one-value mutation of it, as the hand lookups did" in {
    val islands = files(Fixtures).filter(p => p.toString.contains("rottentomatoes")).flatMap { p =>
      Try(RottenTomatoesScorecard.blocks(Files.readString(p))).getOrElse(Seq.empty[String])
    }
    val mutated = islands.flatMap((text: String) => JsonText.parsed(text).toSeq.flatMap(mutations).map(Json.stringify))
    prove("scorecard", (islands ++ mutated ++ Seq("", "nope", "[]", """{"criticsScore":{"score":"94"}}""", """{"criticsScore":{"score":null}}""")).distinct, scorecard, 100)
  }
}

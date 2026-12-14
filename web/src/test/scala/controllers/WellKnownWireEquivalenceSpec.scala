package controllers

import models.InstalledBuildSlugs
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*

import scala.util.{Failure, Success, Try}

/** The proof that decoding the AASA file into wire classes changed no byte of what is served: a frozen copy of the
 *  hand-walked reader against the new one, over the checked-in file and every one-value mutation of it. */
class WellKnownWireEquivalenceSpec extends AnyFlatSpec with Matchers {

  private val Mistypes = Seq(JsNull, JsNumber(5), JsString("x"), JsBoolean(true), JsBoolean(false), Json.arr(1), Json.arr(), Json.obj())

  private def mutations(base: JsValue): Seq[JsValue] = base +: (base match {
    case obj: JsObject =>
      obj.fields.toSeq.flatMap { case (key, value) =>
        (obj - key) +: Mistypes.map(v => obj + (key -> v)) ++: mutations(value).tail.map(inner => obj + (key -> inner))
      }
    case arr: JsArray => arr.value.indices.flatMap(i => JsArray(arr.value.patch(i, Nil, 1)) +: Mistypes.map(v => JsArray(arr.value.updated(i, v)))) ++
      arr.value.indices.flatMap(i => mutations(arr.value(i)).tail.map(inner => JsArray(arr.value.updated(i, inner))))
    case _ => Nil
  })

  private def frozen(aasa: String): String = {
    val json       = Json.parse(aasa).as[JsObject]
    val details    = (json \ "applinks" \ "details").as[Seq[JsObject]]
    val (first, rest) = details match {
      case head +: tail => (head, tail)
      case _            => throw new IllegalArgumentException("apple-app-site-association has no applinks.details")
    }
    val components = (first \ "components").as[Seq[JsObject]]
    val (excludes, claims) = components.span(c => (c \ "exclude").asOpt[Boolean].contains(true))
    val added = InstalledBuildSlugs.misopened.flatMap { case (country, segment) =>
      Seq(s"${country.pathPrefix}/$segment/", s"${country.pathPrefix}/$segment/*")
        .map(path => Json.obj("/" -> path, "exclude" -> JsTrue))
    }
    val detail   = first + ("components" -> JsArray(excludes ++ added ++ claims))
    val applinks = (json \ "applinks").as[JsObject] + ("details" -> JsArray(detail +: rest))
    Json.prettyPrint(json + ("applinks" -> applinks))
  }

  private def outcome(run: => String): Either[String, String] = Try(run) match {
    case Success(text) => Right(text)
    case Failure(e)    => Left(e.getClass.getSimpleName)
  }

  "withInstalledBuildExcludes" should "serve the same bytes as the frozen reader over the file and every one-value mutation of it" in {
    val file = scala.io.Source.fromResource("wellknown/apple-app-site-association", getClass.getClassLoader).mkString
    WellKnownController.withInstalledBuildExcludes(file) shouldBe frozen(file)
    val bodies = mutations(Json.parse(file)).map(Json.stringify) ++ Seq("[]", "null", "{}", "\"s\"")
    bodies.foreach(text => withClue(text.take(300))(outcome(WellKnownController.withInstalledBuildExcludes(text)) shouldBe outcome(frozen(text))))
    info(s"${bodies.size} bodies")
  }
}

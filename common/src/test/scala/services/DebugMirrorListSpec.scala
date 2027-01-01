package services

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json

/** The list the local-mirror sync reads is the registry's mirrored collections, each with its reason. */
class DebugMirrorListSpec extends AnyFlatSpec with Matchers {

  "The rendered mirror list" should "name every mirrored collection with why, and say what the list is" in {
    val rendered = Json.parse(DebugMirror.rendered)
    (rendered \ "collections").as[Seq[play.api.libs.json.JsObject]].map(c => (c \ "name").as[String]).toSet shouldBe DebugMirror.Collections
    (rendered \ "collections").as[Seq[play.api.libs.json.JsObject]].map(c => (c \ "why").as[String]) should not contain ""
    (rendered \ "_about").as[String] should include("local prod mirror")
  }
}

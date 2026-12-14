package controllers

import org.scalatest.OptionValues.*
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.Json
import play.api.test.Helpers.*
import services.auth.KeyedAuthExchangeCodeStore
import models.EnqueueResult
import models.TaskType

import scala.util.{Failure, Success}

/** The plain-value answers the controllers share their decisions through: no request, store, clock or queue. */
class EffectFreeAnswersSpec extends AnyFlatSpec with Matchers {

  private def event(js: play.api.libs.json.JsObject): ImageLoadBeacon.Event = js.as[ImageLoadBeacon.Event]

  "ImageLoadBeacon.recordings" should "record a success on its service, and on the proxy's when it went through it" in {
    val proxied = event(Json.obj("success" -> true, "proxied" -> true))
    ImageLoadBeacon.recordings(proxied, "cdn.example") shouldBe Seq(
      ImageLoadBeacon.Recording.Succeeded("img: cdn.example"), ImageLoadBeacon.Recording.Succeeded(ImageLoadBeacon.ProxyService))
  }

  it should "mark a fallback load on its service" in {
    ImageLoadBeacon.recordings(event(Json.obj("success" -> true, "fallback" -> true)), "cdn.example") shouldBe
      Seq(ImageLoadBeacon.Recording.Succeeded(s"img: cdn.example${ImageLoadBeacon.FallbackSuffix}"))
  }

  it should "record a failure with its error cut to 200 characters, or a default one" in {
    ImageLoadBeacon.recordings(event(Json.obj("error" -> ("x" * 300))), "h") shouldBe Seq(ImageLoadBeacon.Recording.Failed("img: h", "x" * 200))
    ImageLoadBeacon.recordings(event(Json.obj()), "h") shouldBe Seq(ImageLoadBeacon.Recording.Failed("img: h", "image load failed"))
  }

  "ImageLoadBeacon.hostOf" should "read the host or an empty one" in {
    ImageLoadBeacon.hostOf(event(Json.obj("host" -> "a.b"))) shouldBe "a.b"
    ImageLoadBeacon.hostOf(event(Json.obj())) shouldBe ""
  }

  "An ImageLoadBeacon.Beacon" should "decode its events, read a mistyped field as its default, and hold none when any event is no object" in {
    Json.obj("events" -> Json.arr(Json.obj("host" -> "a.b", "success" -> true))).as[ImageLoadBeacon.Beacon].events shouldBe
      Seq(ImageLoadBeacon.Event(Some("a.b"), success = true, fallback = false, proxied = false, error = None))
    Json.obj("events" -> Json.arr(Json.obj("host" -> 5, "success" -> "yes"))).as[ImageLoadBeacon.Beacon].events shouldBe
      Seq(ImageLoadBeacon.Event(None, success = false, fallback = false, proxied = false, error = None))
    Json.obj("events" -> Json.arr(Json.obj("success" -> true), 7)).as[ImageLoadBeacon.Beacon].events shouldBe Nil
    Json.obj("events" -> "none").as[ImageLoadBeacon.Beacon].events shouldBe Nil
  }

  "AccountController.reply" should "clear the session on 204 and keep it on a failed deletion" in {
    val ok = AccountController.reply(Success(()))
    ok.header.status shouldBe 204
    ok.newSession.value.data shouldBe empty
    val failed = AccountController.reply(Failure(new RuntimeException("down")))
    failed.header.status shouldBe 503
    failed.newSession shouldBe None
  }

  "NativeSignInController.tokenRequest" should "name the field a body lacks" in {
    NativeSignInController.tokenRequest(Json.obj("token" -> "t")).left.map(_.header.status) shouldBe Left(400)
    NativeSignInController.tokenRequest(Json.obj("provider" -> "p")).left.map(_.header.status) shouldBe Left(400)
  }

  it should "carry the optional name and redirect URI" in {
    NativeSignInController.tokenRequest(Json.obj("provider" -> "apple", "token" -> "t", "fullName" -> "Ann")) shouldBe
      Right(NativeSignInController.TokenRequest("apple", "t", Some("Ann"), None))
  }

  "TaskRunController" should "refuse an unknown job and report whether a run was added or already queued" in {
    TaskRunController.unknownJob("x").header.status shouldBe 400
    val added = contentAsJson(scala.concurrent.Future.successful(TaskRunController.enqueued("imdb", TaskType.RefreshAllImdb, EnqueueResult.Added)))
    (added \ "enqueued").as[Boolean] shouldBe true
    (added \ "duplicate").as[Boolean] shouldBe false
    val dup = contentAsJson(scala.concurrent.Future.successful(TaskRunController.enqueued("imdb", TaskType.RefreshAllImdb, EnqueueResult.Duplicate)))
    (dup \ "duplicate").as[Boolean] shouldBe true
  }

  "KeyedAuthExchangeCodeStore.notStoredBecause" should "say why a code was not stored, and nothing when it was" in {
    KeyedAuthExchangeCodeStore.notStoredBecause(Success(true)) shouldBe None
    KeyedAuthExchangeCodeStore.notStoredBecause(Success(false)) shouldBe Some("the code is already held")
    KeyedAuthExchangeCodeStore.notStoredBecause(Failure(new RuntimeException("mongo down"))) shouldBe Some("mongo down")
  }
}

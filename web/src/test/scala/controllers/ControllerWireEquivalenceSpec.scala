package controllers

import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*

/** The proof that decoding the controllers' request bodies into wire classes changed no answer: a frozen copy of each
 *  hand-written reader (the JSON lookups it replaced) against the new one, over a recorded-shape body and every
 *  one-value mutation of it (a key removed, nulled or mistyped, at any depth) plus bodies of the wrong JSON type. */
class ControllerWireEquivalenceSpec extends AnyFlatSpec with Matchers {

  private def mutations(base: JsValue): Seq[JsValue] = base +: (base match {
    case obj: JsObject =>
      obj.fields.toSeq.flatMap { case (key, value) =>
        val replaced = Seq(JsNull, JsNumber(5), JsString("x"), JsBoolean(true), Json.arr(1), Json.obj()).map(v => obj + (key -> v))
        (obj - key) +: replaced ++: mutations(value).tail.map(inner => obj + (key -> inner))
      }
    case arr: JsArray => arr.value.indices.flatMap(i => Seq(JsNull, JsNumber(5), Json.arr()).map(v => JsArray(arr.value.updated(i, v)))) ++
      arr.value.indices.flatMap(i => mutations(arr.value(i)).tail.map(inner => JsArray(arr.value.updated(i, inner))))
    case _ => Nil
  })

  private def compared[A](bases: Seq[JsValue])(old: JsValue => A, now: JsValue => A): Int = {
    val all = bases.flatMap(mutations) ++ Seq(JsNull, Json.arr(), JsString("s"), JsNumber(1), Json.obj(), JsBoolean(true))
    all.foreach(js => withClue(Json.stringify(js))(now(js) shouldBe old(js)))
    all.size
  }

  "The image beacon" should "record as the frozen lookups did over every mutation" in {
    def frozen(body: JsValue): Seq[ImageLoadBeacon.Recording] = {
      def host(e: JsObject) = (e \ "host").asOpt[String].getOrElse("")
      def recordings(e: JsObject, host: String): Seq[ImageLoadBeacon.Recording] = {
        val success  = (e \ "success").asOpt[Boolean].getOrElse(false)
        val fallback = (e \ "fallback").asOpt[Boolean].getOrElse(false)
        val proxied  = (e \ "proxied").asOpt[Boolean].getOrElse(false)
        val service  = if (fallback) s"img: $host${ImageLoadBeacon.FallbackSuffix}" else s"img: $host"
        if (success) ImageLoadBeacon.Recording.Succeeded(service) +: (if (proxied) Seq(ImageLoadBeacon.Recording.Succeeded(ImageLoadBeacon.ProxyService)) else Nil)
        else Seq(ImageLoadBeacon.Recording.Failed(service, (e \ "error").asOpt[String].getOrElse("image load failed").take(200)))
      }
      (body \ "events").asOpt[Seq[JsObject]].getOrElse(Seq.empty).flatMap(e => recordings(e, host(e)))
    }
    def now(body: JsValue): Seq[ImageLoadBeacon.Recording] =
      body.as[ImageLoadBeacon.Beacon].events.flatMap(e => ImageLoadBeacon.recordings(e, ImageLoadBeacon.hostOf(e)))
    val events = Json.arr(
      Json.obj("host" -> "m.media-amazon.com", "success" -> false, "fallback" -> true, "error" -> "img load failed"),
      Json.obj("host" -> "image.tmdb.org", "success" -> true, "proxied" -> true),
      Json.obj("success" -> false, "error" -> ("x" * 300)))
    info(s"${compared(Seq(Json.obj("events" -> events)))(frozen, now)} bodies")
  }

  "A native token body" should "answer as the frozen lookups did over every mutation" in {
    def frozen(body: JsValue): Either[Int, (String, String, Option[String], Option[String])] =
      ((body \ "provider").asOpt[String], (body \ "token").asOpt[String]) match {
        case (None, _) => Left(1)
        case (_, None) => Left(2)
        case (Some(provider), Some(token)) => Right((provider, token, (body \ "fullName").asOpt[String], (body \ "redirectUri").asOpt[String]))
      }
    def now(body: JsValue) = NativeSignInController.tokenRequest(body) match {
      case Left(result) => Left(if (bodyText(result).contains("provider")) 1 else 2)
      case Right(r)     => Right((r.provider, r.token, r.fullName, r.redirectUri))
    }
    val base = Json.obj("provider" -> "apple", "token" -> "t", "fullName" -> "Ann", "redirectUri" -> "https://k/cb")
    info(s"${compared(Seq(base))(frozen, now)} bodies")
  }

  "A native exchange body" should "read as the frozen lookups did over every mutation" in {
    val base = Json.obj("code" -> "c", "verifier" -> "v")
    info(s"${compared(Seq(base))(
      body => ((body \ "code").asOpt[String], (body \ "code").asOpt[String].flatMap(_ => (body \ "verifier").asOpt[String])),
      body => { val wire = body.as[NativeSignInController.ExchangeBody]; (wire.code, wire.code.flatMap(_ => wire.verifier)) })} bodies")
  }

  "A language pick" should "decide as the frozen lookups did over every mutation" in {
    def frozen(body: JsValue): Either[String, Option[Option[String]]] = (body \ "language").toOption match {
      case None         => Right(None)
      case Some(JsNull) => Right(Some(None))
      case Some(js)     => js.asOpt[String] match {
        case Some(code) if LanguageNames.Codes.contains(code) => Right(Some(Some(code)))
        case Some(code) => Left(s"language must be one of ${LanguageNames.Codes.mkString(", ")}, got $code")
        case None       => Left("language must be a string")
      }
    }
    val bases = Seq(Json.obj("language" -> "pl", "hiddenFilms" -> Json.arr("A")), Json.obj("language" -> "xx"), Json.obj("language" -> JsNull))
    info(s"${compared(bases)(frozen, UserStateController.languageFrom)} bodies")
  }

  "An env config flip body" should "read as the frozen lookups did over every mutation" in {
    val base = Json.obj("key" -> "KINOWO_TICK", "value" -> "15")
    info(s"${compared(Seq(base))(
      body => ((body \ "key").asOpt[String].getOrElse(""), (body \ "value").asOpt[String].getOrElse("")),
      body => { val flip = body.as[EnvConfigController.FlipRequest]; (flip.key, flip.value) })} bodies")
  }

  private def bodyText(result: play.api.mvc.Result): String = result.body match {
    case play.api.http.HttpEntity.Strict(data, _) => data.utf8String
    case other                                    => fail(s"unexpected entity $other")
  }
}

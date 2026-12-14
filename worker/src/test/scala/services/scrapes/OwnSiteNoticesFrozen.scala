package services.scrapes

import play.api.libs.json.{JsString, JsValue, Json}

/** The hand-lookup readers of `closure-notices.json` and `venue-websites.json`, frozen as they were before the wire rewrite. Delete once landed. */
object OwnSiteNoticesFrozen {
  def notices(text: String): OwnSiteEvidence.Notices = {
    val json = Json.parse(text)
    OwnSiteEvidence.Notices((json \ "closure").as[Seq[String]], (json \ "parked").as[Seq[String]])
  }

  def websites(text: String): Map[String, String] =
    Json.parse(text).as[Map[String, JsValue]].collect {
      case (venue, JsString(url)) if !venue.startsWith("_") => venue -> url
    }
}

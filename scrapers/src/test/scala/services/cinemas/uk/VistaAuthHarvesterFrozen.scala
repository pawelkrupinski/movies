package services.cinemas.uk

import play.api.libs.json.Json
import tools.JsonText

import java.util.Base64

/** The two JSON reads of [[VistaAuthHarvester]] as the hand lookups made them; delete with the equivalence spec once landed. */
object VistaAuthHarvesterFrozen {

  def jwtExpiryMillis(jwt: String): Option[Long] =
    jwt.split('.') match {
      case Array(_, payload, _*) =>
        val decoded = try Some(Base64.getUrlDecoder.decode(payload)) catch { case _: IllegalArgumentException => None }
        decoded.flatMap(JsonText.parsed).flatMap(json => (json \ "exp").asOpt[Long]).map(_ * 1000L)
      case _ => None
    }

  def browserHtml(body: String): Option[String] = (Json.parse(body) \ "browserHtml").asOpt[String]
}

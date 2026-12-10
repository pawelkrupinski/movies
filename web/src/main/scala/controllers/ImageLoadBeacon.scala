package controllers

import play.api.libs.json.JsObject
import services.UptimeRecorder

/** Browser-reported image load outcomes (`POST /uptime/img-event`) recorded as the
 *  `img:` rows of the uptime monitor — see `ImageEventController.imgEvent` for what each
 *  field means and why the endpoint is anonymous.
 *
 *  [[ImageOriginRoster]] bounds the rows a caller can create and
 *  [[ImageLoadBeacon.MaxEventsPerBeacon]] the records one beacon can carry. */
final class ImageLoadBeacon(monitor: UptimeRecorder) {

  private val imageOrigins = new ImageOriginRoster()

  def record(events: Seq[JsObject]): Unit =
    events.take(ImageLoadBeacon.MaxEventsPerBeacon).foreach(recordOne)

  private def recordOne(e: JsObject): Unit =
    ImageLoadBeacon.recordings(e, imageOrigins.label(ImageLoadBeacon.hostOf(e))).foreach(recorded)

  private def recorded(recording: ImageLoadBeacon.Recording): Unit = recording match {
    case ImageLoadBeacon.Recording.Succeeded(service)     => monitor.recordSuccess(service)
    case ImageLoadBeacon.Recording.Failed(service, error) => monitor.recordFailure(service, error)
  }
}

object ImageLoadBeacon {

  /** What one image load event adds to the uptime monitor. */
  enum Recording {
    case Succeeded(service: String)
    case Failed(service: String, error: String)
  }

  /** The host an event names, before the roster labels it. */
  def hostOf(e: JsObject): String = (e \ "host").asOpt[String].getOrElse("")

  /** The recordings one event makes under its roster-labelled `host`: a success on its service (and on the proxy's,
   *  when it went through it), or a failure with its error. */
  def recordings(e: JsObject, host: String): Seq[Recording] = {
    val success  = (e \ "success").asOpt[Boolean].getOrElse(false)
    val fallback = (e \ "fallback").asOpt[Boolean].getOrElse(false)
    val proxied  = (e \ "proxied").asOpt[Boolean].getOrElse(false)
    val service  = if (fallback) s"img: $host$FallbackSuffix" else s"img: $host"
    if (success) Recording.Succeeded(service) +: (if (proxied) Seq(Recording.Succeeded(ProxyService)) else Nil)
    else Seq(Recording.Failed(service, (e \ "error").asOpt[String].getOrElse("image load failed").take(200)))
  }

  /** The suffix of a host's row for its non-primary (fallback) poster loads. */
  val FallbackSuffix = " · fallback"

  /** The poster proxy's own row, fed the loads it served. */
  val ProxyService = s"img: ${tools.PosterProxy.ProxyHost}"

  /** The records one beacon may carry. */
  val MaxEventsPerBeacon = 500
}

package controllers

import play.api.libs.functional.syntax.*
import play.api.libs.json.Reads
import services.UptimeRecorder
import tools.WireReads

/** Browser-reported image load outcomes (`POST /uptime/img-event`) recorded as the
 *  `img:` rows of the uptime monitor — see `ImageEventController.imgEvent` for what each
 *  field means and why the endpoint is anonymous.
 *
 *  [[ImageOriginRoster]] bounds the rows a caller can create and
 *  [[ImageLoadBeacon.MaxEventsPerBeacon]] the records one beacon can carry. */
final class ImageLoadBeacon(monitor: UptimeRecorder) {

  private val imageOrigins = new ImageOriginRoster()

  def record(events: Seq[ImageLoadBeacon.Event]): Unit =
    events.take(ImageLoadBeacon.MaxEventsPerBeacon).foreach(recordOne)

  private def recordOne(e: ImageLoadBeacon.Event): Unit =
    ImageLoadBeacon.recordings(e, imageOrigins.label(ImageLoadBeacon.hostOf(e))).foreach(recorded)

  private def recorded(recording: ImageLoadBeacon.Recording): Unit = recording match {
    case ImageLoadBeacon.Recording.Succeeded(service)     => monitor.recordSuccess(service)
    case ImageLoadBeacon.Recording.Failed(service, error) => monitor.recordFailure(service, error)
  }
}

object ImageLoadBeacon {

  /** One image load event as the browser's tracker reports it; an absent or mistyped field reads as its default. */
  final case class Event(host: Option[String], success: Boolean, fallback: Boolean, proxied: Boolean, error: Option[String])

  /** A beacon body: its events, empty when `events` is absent, no array, or holds anything that is no object. */
  final case class Beacon(events: Seq[Event])

  private def flag(field: String): Reads[Boolean] = WireReads.lenient[Boolean](field).map(_.getOrElse(false))

  private val eventFields: Reads[Event] = (WireReads.lenient[String]("host") and flag("success") and flag("fallback") and
    flag("proxied") and WireReads.lenient[String]("error"))(Event.apply)

  given Reads[Event] = Reads.JsObjectReads.andThen(eventFields)
  given Reads[Beacon] = WireReads.lenient[Seq[Event]]("events").map(events => Beacon(events.getOrElse(Nil)))

  /** What one image load event adds to the uptime monitor. */
  enum Recording {
    case Succeeded(service: String)
    case Failed(service: String, error: String)
  }

  /** The host an event names, before the roster labels it. */
  def hostOf(e: Event): String = e.host.getOrElse("")

  /** The recordings one event makes under its roster-labelled `host`: a success on its service (and on the proxy's,
   *  when it went through it), or a failure with its error. */
  def recordings(e: Event, host: String): Seq[Recording] = {
    val service = if e.fallback then s"img: $host$FallbackSuffix" else s"img: $host"
    if e.success then Recording.Succeeded(service) +: (if e.proxied then Seq(Recording.Succeeded(ProxyService)) else Nil)
    else Seq(Recording.Failed(service, e.error.getOrElse("image load failed").take(200)))
  }

  /** The suffix of a host's row for its non-primary (fallback) poster loads. */
  val FallbackSuffix = " · fallback"

  /** The poster proxy's own row, fed the loads it served. */
  val ProxyService = s"img: ${tools.PosterProxy.ProxyHost}"

  /** The records one beacon may carry. */
  val MaxEventsPerBeacon = 500
}

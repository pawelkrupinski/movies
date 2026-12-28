package models

import tools.DriverEquality.given

import org.bson.codecs.{Codec, DecoderContext, EncoderContext}
import org.bson.{BsonReader, BsonType, BsonWriter}
import tools.{BsonReads, JavaTimeCodecs}

/** A showtime, written and read by hand: `Showtime` is not a case class (see it), so no macro
 *  derives its codec. Writes the shape the macro codec wrote with `IgnoreNone` — `dateTime`, then
 *  `bookingUrl` and `room` when set, then `format`, always — and reads as it read (`ShowtimeDecodeSpec`
 *  pins every stored shape): an absent or null optional field is `None`, a missing `room`/`format`
 *  takes its default, an unknown field is skipped, a missing `dateTime` fails.
 *
 *  Field by field, too, for speed: a US corpus pass, and a US boot's cache hydrate, each decode
 *  ~1.7M of them, and the macro codec's per-document machinery — a map of the fields read, the
 *  lookups and boxing to build one — was most of the census's CPU and a large share of its
 *  allocation (JFR over the US mirror, 2026-09-30). Stateless. */
object ShowtimeCodec extends Codec[Showtime] {
  override def getEncoderClass: Class[Showtime] = classOf[Showtime]
  override def encode(w: BsonWriter, v: Showtime, c: EncoderContext): Unit = write(w, v, c, null)

  /** `v` as a row whose `bookingUrlPrefix` is `prefix` stores it: the URL after the prefix as
   *  `bookingUrlRest` — or, with no prefix or a URL that does not start with it, whole. */
  def write(w: BsonWriter, v: Showtime, c: EncoderContext, prefix: String): Unit = {
    w.writeStartDocument()
    w.writeName("dateTime")
    JavaTimeCodecs.localDateTime.encode(w, v.dateTime, c)
    v.bookingUrl.foreach { url =>
      if prefix != null && url.startsWith(prefix) then w.writeString("bookingUrlRest", url.substring(prefix.length))
      else w.writeString("bookingUrl", url)
    }
    v.room.foreach(w.writeString("room", _))
    w.writeStartArray("format")
    v.format.foreach(w.writeString)
    w.writeEndArray()
    w.writeEndDocument()
  }

  /** A row's showtimes, split at the booking-URL prefix they share: that prefix once, as the
   *  row's `bookingUrlPrefix`, then the `showtimes` array, each holding only the rest of its URL.
   *  A row whose URLs share no prefix — fewer than two, or different sites — is written whole.
   *  The prefix comes from the row's own URLs on every write, so a cinema that moves its booking
   *  pages is written at its new prefix; nothing outside the row is needed to read it back. */
  def writeShowtimes(w: BsonWriter, showtimes: Seq[Showtime], c: EncoderContext): Unit = {
    val common = Showtime.commonUrlPrefix(showtimes)
    val prefix = if common.isEmpty then null else common
    if prefix != null then w.writeString(RowPrefixField, prefix)
    w.writeStartArray("showtimes")
    showtimes.foreach(write(w, _, c, prefix))
    w.writeEndArray()
  }

  override def decode(r: BsonReader, c: DecoderContext): Showtime = read(r, c, null)

  /** A showtime of a row whose `bookingUrlPrefix` is `prefix` — null when the row stores none, or
   *  stores it after its showtimes, which leaves a stored remainder [[Showtime.awaitsRowPrefix]]
   *  until [[completed]] puts the prefix in front of it. */
  def read(r: BsonReader, c: DecoderContext, prefix: String): Showtime = {
    var dateTime: java.time.LocalDateTime = null
    var bookingUrl, room = Option.empty[String]
    var rest: String     = null
    var format: List[String] = Nil
    r.readStartDocument()
    while r.readBsonType() != BsonType.END_OF_DOCUMENT do {
      r.readName() match {
        case "dateTime"       => dateTime = JavaTimeCodecs.localDateTime.decode(r, c)
        case "bookingUrl"     => bookingUrl = BsonReads.optionalString(r)
        case "bookingUrlRest" => rest = BsonReads.optionalString(r).orNull
        case "room"           => room = BsonReads.optionalString(r)
        case "format"         => format = BsonReads.strings(r)
        case _                => r.skipValue()
      }
    }
    r.readEndDocument()
    if dateTime == null then throw new org.bson.codecs.configuration.CodecConfigurationException("Showtime: no dateTime")
    if rest != null && bookingUrl.isEmpty then Showtime.stored(dateTime, prefix, rest, room, format)
    else Showtime(dateTime, bookingUrl, room, format)
  }

  /** A row's showtimes, read before or after its `bookingUrlPrefix` (`prefix`, null if it has
   *  none): each one still awaiting the prefix completed with it. The showtimes themselves when
   *  none was — every row stored whole, and every row whose prefix came first. */
  def completed(showtimes: Seq[Showtime], prefix: String): Seq[Showtime] =
    if showtimes.exists(_.awaitsRowPrefix) then showtimes.map(_.withRowPrefix(prefix)) else showtimes

  /** The row field [[read]]'s remainders are split from. */
  val RowPrefixField = "bookingUrlPrefix"
}

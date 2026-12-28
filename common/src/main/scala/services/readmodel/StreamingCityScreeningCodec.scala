package services.readmodel

import tools.DriverEquality.given

import models.{CardId, CityScreening, CitySlug, ScreeningId, Showtime}
import org.bson.codecs.{Codec, DecoderContext, EncoderContext}
import org.bson.{BsonReader, BsonType, BsonWriter}
import models.ShowtimeCodec

/**
 * A `web_screenings` row read field by field, its showtimes through the movies' hand-written
 * `ShowtimeCodec`. It reads as [[DefaultingCodec]] over the macro codec did — a missing field takes the empty
 * screening's value, an absent or null `filmUrl` is `None`, any other null is null, an unknown field
 * is skipped — without
 * first decoding each row into a `BsonDocument` and then decoding that: every row's showtimes went
 * through both, and a whole-collection read is ~108k rows and ~1.7M showtimes on the US (JFR).
 * Written by its own `encode` in the macro codec's shape, booking URLs split at their row's shared
 * prefix. `ReadModelCodecsSpec` pins every stored shape to the old reading.
 */
private[readmodel] object StreamingCityScreeningCodec extends Codec[CityScreening] {
  override def getEncoderClass: Class[CityScreening] = classOf[CityScreening]
  /** As the macro codec wrote it (`IgnoreNone`: an absent `filmUrl` is omitted), its showtimes
   *  split at their row's prefix ([[ShowtimeCodec.writeShowtimes]]). */
  override def encode(w: BsonWriter, v: CityScreening, c: EncoderContext): Unit = {
    w.writeStartDocument()
    w.writeString("_id", v._id.value)
    w.writeString("filmId", v.filmId.value)
    w.writeString("city", v.city.value)
    w.writeString("cinema", v.cinema)
    v.filmUrl.foreach(w.writeString("filmUrl", _))
    ShowtimeCodec.writeShowtimes(w, v.showtimes, c)
    w.writeStartArray("listingKeys")
    v.listingKeys.foreach(w.writeString)
    w.writeEndArray()
    w.writeEndDocument()
  }
  override def decode(r: BsonReader, c: DecoderContext): CityScreening = {
    val row = new CityScreeningFields(r, c)
    r.readStartDocument()
    while r.readBsonType() != BsonType.END_OF_DOCUMENT do row.read(r.readName())
    r.readEndDocument()
    row.result
  }
}

/** One `screenings` row's fields as [[StreamingCityScreeningCodec]] reads them off `r`. */
private final class CityScreeningFields(r: BsonReader, c: DecoderContext) {
  private var id, filmId, city, cinema = ""
  private var filmUrl     = Option.empty[String]
  private var shows       = Seq.empty[Showtime]
  private var listingKeys = Seq.empty[String]
  private var urlPrefix: String = null

  def read(name: String): Unit = name match {
    case "_id"         => id = nullable(r.readString())
    case "filmId"      => filmId = nullable(r.readString())
    case "city"        => city = nullable(r.readString())
    case "cinema"      => cinema = nullable(r.readString())
    case "filmUrl"     => filmUrl = Option(nullable(r.readString()))
    case "showtimes"   => shows = nullable(array(ShowtimeCodec.read(r, c, urlPrefix)))
    case ShowtimeCodec.RowPrefixField => urlPrefix = nullable(r.readString())
    case "listingKeys" => listingKeys = nullable(array(r.readString()))
    case _             => r.skipValue()
  }

  def result: CityScreening =
    CityScreening(ScreeningId(id), CardId(filmId), CitySlug(city), cinema, filmUrl, if shows == null then null else ShowtimeCodec.completed(shows, urlPrefix), listingKeys)

  // A stored null reads as the macro reads it: `None` for the optional, null for anything else.
  private def nullable[A](read: => A): A = if r.getCurrentBsonType == BsonType.NULL then { r.readNull(); null.asInstanceOf[A] } else read

  private def array[A](element: => A): Seq[A] = {
    val out = Vector.newBuilder[A]
    r.readStartArray()
    while r.readBsonType() != BsonType.END_OF_DOCUMENT do out += element
    r.readEndArray()
    out.result()
  }
}

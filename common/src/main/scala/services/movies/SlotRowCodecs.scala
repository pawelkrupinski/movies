package services.movies

import tools.DriverEquality.given

import java.time.Instant

import models.{FilmId, Showtime, ShowtimeCodec, SourceData}
import org.bson.codecs.{Codec, DecoderContext, EncoderContext}
import org.bson.{BsonReader, BsonType, BsonWriter}
import tools.BsonReads

/** The fields every slot-keyed side row carries — its composite `_id`, `filmId`, `slotKey`, `updatedAt` and
 *  `listingKey` — read field by field as the macro codec reads them (an absent or null `listingKey` is `None`); each
 *  row's own fields are its `readOwn`'s, which skips what it does not know. */
private[movies] abstract class SlotKeyedRowFields {
  protected var id, filmId, slotKey = Option.empty[String]
  protected var updatedAt           = Option.empty[Instant]
  protected var listingKey          = Option.empty[String]

  /** Read one field of the row. */
  final def read(name: String, r: BsonReader, c: DecoderContext): Unit = name match {
    case "_id"        => id = Some(r.readString())
    case "filmId"     => filmId = Some(r.readString())
    case "slotKey"    => slotKey = Some(r.readString())
    case "updatedAt"  => updatedAt = Some(Instant.ofEpochMilli(r.readDateTime()))
    case "listingKey" => listingKey = BsonReads.optionalString(r)
    case other        => readOwn(other, r, c)
  }

  /** Read every field of the document `r` is at. */
  final def readDocument(r: BsonReader, c: DecoderContext): this.type = {
    r.readStartDocument()
    while r.readBsonType() != BsonType.END_OF_DOCUMENT do read(r.readName(), r, c)
    r.readEndDocument()
    this
  }

  protected def readOwn(name: String, r: BsonReader, c: DecoderContext): Unit

  /** The key fields read — `None` when the row lacks one. */
  protected def key: Option[SlotKeyedRowFields.Key] =
    for { i <- id; f <- filmId; s <- slotKey; u <- updatedAt } yield SlotKeyedRowFields.Key(i, FilmId(f), s, u)
}

private[movies] object SlotKeyedRowFields {
  /** A slot-keyed row's required key fields. */
  final case class Key(id: String, filmId: FilmId, slotKey: String, updatedAt: Instant)
}

/** A `screenings` row read field by field — its showtimes through [[ShowtimeCodec]].
 *  ~108k rows a US pass. Written by the macro codec; read as it reads, as above. */
private[movies] object StreamingScreeningsCodec extends Codec[StoredScreeningsDto] {
  override def getEncoderClass: Class[StoredScreeningsDto] = classOf[StoredScreeningsDto]
  /** As the macro codec wrote it (`WritingNone`: an absent `listingKey` is null), its showtimes
   *  split at their row's prefix ([[ShowtimeCodec.writeShowtimes]]). */
  override def encode(w: BsonWriter, v: StoredScreeningsDto, c: EncoderContext): Unit = {
    w.writeStartDocument()
    w.writeString("_id", v._id)
    w.writeString("filmId", v.filmId.value)
    w.writeString("slotKey", v.slotKey)
    ShowtimeCodec.writeShowtimes(w, v.showtimes, c)
    w.writeDateTime("updatedAt", v.updatedAt.toEpochMilli)
    v.listingKey match {
      case Some(key) => w.writeString("listingKey", key)
      case None      => w.writeNull("listingKey")
    }
    w.writeEndDocument()
  }
  override def decode(r: BsonReader, c: DecoderContext): StoredScreeningsDto = new ScreeningsRowFields().readDocument(r, c).result

  /** A `screenings` row's fields as [[StreamingScreeningsCodec]] reads them; `result` fails on a missing required one. */
  private final class ScreeningsRowFields extends SlotKeyedRowFields {
    private var urlPrefix         = Option.empty[String]
    private val showtimes         = Vector.newBuilder[Showtime]
    private var sawShowtimes      = false

    protected def readOwn(name: String, r: BsonReader, c: DecoderContext): Unit = name match {
      case ShowtimeCodec.RowPrefixField => urlPrefix = BsonReads.optionalString(r)
      case "showtimes"                  => readShowtimes(r, c)
      case _                            => r.skipValue()
    }

    private def readShowtimes(r: BsonReader, c: DecoderContext): Unit = {
      sawShowtimes = true
      r.readStartArray()
      while r.readBsonType() != BsonType.END_OF_DOCUMENT do showtimes += ShowtimeCodec.read(r, c, urlPrefix)
      r.readEndArray()
    }

    def result: StoredScreeningsDto = {
      val row = key.filter(_ => sawShowtimes).getOrElse(BsonReads.missingRequired("StoredScreeningsDto", id))
      StoredScreeningsDto(row.id, row.filmId, row.slotKey, ShowtimeCodec.completed(showtimes.result(), urlPrefix), row.updatedAt, listingKey)
    }
  }
}

/** A `movie_slots` row read field by field — its slot through the backward-compatible
 *  [[SourceData]] codec. ~113k rows a US pass. Written by the macro codec; read as it reads:
 *  an absent or null `listingKey` is `None`, an unknown field is skipped, a missing required
 *  field fails (`SlotDecodeSpec`). */
private[movies] final class StreamingSlotCodec(macroCodec: Codec[StoredSlotDto], sourceData: Codec[SourceData])
    extends Codec[StoredSlotDto] {
  override def getEncoderClass: Class[StoredSlotDto] = classOf[StoredSlotDto]
  override def encode(w: BsonWriter, v: StoredSlotDto, c: EncoderContext): Unit = macroCodec.encode(w, v, c)
  override def decode(r: BsonReader, c: DecoderContext): StoredSlotDto =
    new StreamingSlotCodec.SlotRowFields(sourceData).readDocument(r, c).result
}

private[movies] object StreamingSlotCodec {
  /** A `movie_slots` row's fields as [[StreamingSlotCodec]] reads them; `result` fails on a missing required one. */
  final class SlotRowFields(sourceData: Codec[SourceData]) extends SlotKeyedRowFields {
    private var slot = Option.empty[SourceData]

    protected def readOwn(name: String, r: BsonReader, c: DecoderContext): Unit = name match {
      case "slot" => slot = Some(sourceData.decode(r, c))
      case _      => r.skipValue()
    }

    def result: StoredSlotDto = {
      (for { row <- key; read <- slot } yield StoredSlotDto(row.id, row.filmId, row.slotKey, read, row.updatedAt, listingKey))
        .getOrElse(BsonReads.missingRequired("StoredSlotDto", id))
    }
  }
}

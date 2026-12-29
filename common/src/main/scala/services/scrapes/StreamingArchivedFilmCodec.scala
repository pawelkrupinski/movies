package services.scrapes

import tools.DriverEquality.given

import models.Movie
import org.bson.codecs.{Codec, DecoderContext, EncoderContext}
import org.bson.{BsonReader, BsonType, BsonWriter}
import tools.BsonReads
import models.ShowtimeCodec

/**
 * One film of an archived listing, written and read field by field — so its booking URLs can be
 * stored split at the prefix they share (the film's `bookingUrlPrefix`, each showtime's
 * `bookingUrlRest`), which the macro codec has no way to express — at the prefix its own URLs
 * share on every write, so a venue that moves its booking pages writes the new one. A film
 * whose URLs share none is written whole. Everything else reads and writes as the macro codec did (`IgnoreNone`: an absent optional is omitted, and reads back
 * `None`; `ScrapeArchiveCodecsSpec` pins every stored shape to it). `movie` goes through its
 * macro codec.
 *
 * A US archive is ~5,000 venues and 306 MB, more than half of it booking URLs (2026-10-03),
 * and the identity projection reads all of it every pass.
 *
 * With [[models.ShowtimeReading.Skipped]] it reads a film's listing and leaves its showtimes (`Nil`): the read the identity model's
 * take-up and the projection make, which keep no showtime — on a US boot, decoding them was ~11 CPU-s of take-up.
 */
private[scrapes] final class StreamingArchivedFilmCodec(movies: Codec[Movie], showtimes: models.ShowtimeReading = models.ShowtimeReading.Included) extends Codec[ArchivedFilmDto] {
  override def getEncoderClass: Class[ArchivedFilmDto] = classOf[ArchivedFilmDto]

  override def encode(w: BsonWriter, v: ArchivedFilmDto, c: EncoderContext): Unit = {
    w.writeStartDocument()
    w.writeName("movie")
    movies.encode(w, v.movie, c)
    v.posterUrl.foreach(w.writeString("posterUrl", _))
    v.filmUrl.foreach(w.writeString("filmUrl", _))
    v.synopsis.foreach(w.writeString("synopsis", _))
    strings(w, "cast", v.cast)
    strings(w, "director", v.director)
    ShowtimeCodec.writeShowtimes(w, v.showtimes, c)
    w.writeStartDocument("externalIds")
    v.externalIds.foreach { case (k, id) => w.writeString(k, id) }
    w.writeEndDocument()
    v.trailerUrl.foreach(w.writeString("trailerUrl", _))
    v.ageRating.foreach(w.writeString("ageRating", _))
    v.synopsisExcerpt.foreach(w.writeString("synopsisExcerpt", _))
    v.showtimesDigest.foreach(w.writeInt32("showtimesDigest", _))
    w.writeEndDocument()
  }

  private def strings(w: BsonWriter, name: String, values: Seq[String]): Unit = {
    w.writeStartArray(name)
    values.foreach(w.writeString)
    w.writeEndArray()
  }

  override def decode(r: BsonReader, c: DecoderContext): ArchivedFilmDto = {
    val read = new StreamingArchivedFilmCodec.Fields(showtimes)
    r.readStartDocument()
    while r.readBsonType() != BsonType.END_OF_DOCUMENT do {
      val name = r.readName()
      if !readScalar(read, name, r) then readStructured(read, name, r, c)
    }
    r.readEndDocument()
    read.result()
  }

  /** Read the optional scalar field `name` into `read`; false when `name` is not one. */
  private def readScalar(read: StreamingArchivedFilmCodec.Fields, name: String, r: BsonReader): Boolean =
    name match {
      case "posterUrl"       => read.posterUrl = BsonReads.optionalString(r); true
      case "filmUrl"         => read.filmUrl = BsonReads.optionalString(r); true
      case "synopsis"        => read.synopsis = BsonReads.optionalString(r); true
      case "trailerUrl"      => read.trailerUrl = BsonReads.optionalString(r); true
      case "ageRating"       => read.ageRating = BsonReads.optionalString(r); true
      case "synopsisExcerpt" => read.excerpt = BsonReads.optionalString(r); true
      case "showtimesDigest" => read.showtimesDigest = if r.getCurrentBsonType == BsonType.NULL then { r.readNull(); None } else Some(r.readInt32()); true
      case _                 => false
    }

  /** Read every other field `name` into `read`, skipping one it does not know. */
  private def readStructured(read: StreamingArchivedFilmCodec.Fields, name: String, r: BsonReader, c: DecoderContext): Unit = name match {
    case "movie"       => read.movie = Some(movies.decode(r, c))
    case "cast"        => read.cast = Some(BsonReads.strings(r))
    case "director"    => read.director = Some(BsonReads.strings(r))
    case ShowtimeCodec.RowPrefixField => read.urlPrefix = BsonReads.optionalString(r)
    case "showtimes" if showtimes == models.ShowtimeReading.Skipped => r.skipValue()
    case "showtimes"   => read.showtimes = Some(showtimes(r, c, read.urlPrefix))
    case "externalIds" => read.externalIds = Some(externalIds(r))
    case _             => r.skipValue()
  }

  private def showtimes(r: BsonReader, c: DecoderContext, urlPrefix: Option[String]): Seq[models.Showtime] = {
    val read = Vector.newBuilder[models.Showtime]
    r.readStartArray()
    while r.readBsonType() != BsonType.END_OF_DOCUMENT do read += ShowtimeCodec.read(r, c, urlPrefix)
    r.readEndArray()
    read.result()
  }

  private def externalIds(r: BsonReader): Map[String, String] = {
    val ids = Map.newBuilder[String, String]
    r.readStartDocument()
    while r.readBsonType() != BsonType.END_OF_DOCUMENT do ids += r.readName() -> r.readString()
    r.readEndDocument()
    ids.result()
  }
}

private[scrapes] object StreamingArchivedFilmCodec {

  /** One film's fields as the stream reads them: `None` while a required one is unread. */
  private[scrapes] final class Fields(reading: models.ShowtimeReading) {
    var movie                             = Option.empty[Movie]
    var posterUrl, filmUrl, synopsis      = Option.empty[String]
    var trailerUrl, ageRating, excerpt    = Option.empty[String]
    var cast, director                    = Option.empty[Seq[String]]
    var externalIds                       = Option.empty[Map[String, String]]
    var urlPrefix                         = Option.empty[String]
    var showtimes: Option[Seq[models.Showtime]] = reading match {
      case models.ShowtimeReading.Included => Option.empty[Seq[models.Showtime]]
      case models.ShowtimeReading.Skipped  => Some(Nil)
    }
    var showtimesDigest                   = Option.empty[Int]

    /** The film read; THROWS when a required field is missing. */
    def result(): ArchivedFilmDto =
      (for { read <- movie; castRead <- cast; directors <- director; shows <- showtimes; ids <- externalIds } yield
        ArchivedFilmDto(read, posterUrl, filmUrl, synopsis, castRead, directors,
          ShowtimeCodec.completed(shows, urlPrefix), ids, trailerUrl, ageRating, excerpt, showtimesDigest))
        .getOrElse(throw new org.bson.codecs.configuration.CodecConfigurationException("ArchivedFilmDto: a required field is missing"))
  }
}

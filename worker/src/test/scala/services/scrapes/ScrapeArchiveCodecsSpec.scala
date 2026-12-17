package services.scrapes

import models.{BarrenAttempt, ScrapeOutcome, Showtime, SuccessfulScrape}
import org.bson.codecs.configuration.CodecRegistries.{fromCodecs, fromProviders, fromRegistries}
import org.bson.codecs.{Codec, DecoderContext, EncoderContext}
import org.bson.{BsonDocument, BsonDocumentReader, BsonDocumentWriter}
import org.mongodb.scala.MongoClient.DEFAULT_CODEC_REGISTRY
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.PersistedCodecs
import services.movies.{JavaTimeCodecs, ShowtimeCodec}

import scala.util.Try
import tools.ThePoint.thePoint

/** An archived listing's showtimes go through the movies' hand-written [[ShowtimeCodec]] — a venue's
 *  listing is read back as each of its scrapes lands — and the rest of it through the macro codecs, so
 *  every stored listing reads and writes exactly as the macro codecs around that showtime codec do.
 *  (`ShowtimeDecodeSpec` pins the showtime's own shapes.) */
class ScrapeArchiveCodecsSpec extends AnyFlatSpec with Matchers {

  private val macroRegistry = fromRegistries(
    fromCodecs(JavaTimeCodecs.localDateTime, ShowtimeCodec),
    fromProviders(PersistedCodecs.omittingNone[ScrapeArchiveCodecs.OmittingNone]*),
    DEFAULT_CODEC_REGISTRY)

  private def both(json: String): (Try[StoredScrapeDto], Try[StoredScrapeDto]) = {
    def read(codec: Codec[StoredScrapeDto]) =
      Try(codec.decode(new BsonDocumentReader(BsonDocument.parse(json)), DecoderContext.builder().build()))
    (read(macroRegistry.get(classOf[StoredScrapeDto])), read(ScrapeArchiveCodecs.registry.get(classOf[StoredScrapeDto])))
  }

  private val at = """{ "$date": "2026-12-17T13:00:00Z" }"""
  private def film(showtimes: String*) =
    s"""{ "movie": { "title": "Lalka" }, "cast": [], "director": [], "showtimes": [${showtimes.mkString(", ")}], "externalIds": {} }"""
  private val rows = Seq(
    s"""{ "_id": "Helios", "scrapedAt": $at, "listingComplete": true, "films": [${film(
      s"""{ "dateTime": $at, "bookingUrl": "https://x/1", "room": "Sala 3", "format": ["2D", "NAP"] }""",
      s"""{ "dateTime": $at }""",
      s"""{ "dateTime": $at, "bookingUrl": null, "room": null, "extra": 1 }""")}, ${film()}] }""",
    s"""{ "_id": "Helios", "lastBarren": { "at": $at, "outcome": "error" } }""",
    s"""{ "_id": "Helios", "films": [${film(s"""{ "bookingUrl": "https://x/1" }""")}] }""",
    // Every field of a film set, nulls where a stored optional may hold one, and an unknown field.
    s"""{ "_id": "Helios", "films": [{ "movie": { "title": "Lalka", "runtimeMinutes": 120 }, "posterUrl": "https://p/1", "filmUrl": null,
       |  "synopsis": "S", "cast": ["A", "B"], "director": ["D"], "showtimes": [{ "dateTime": $at }], "externalIds": { "tmdb": "1", "imdb": "tt1" },
       |  "trailerUrl": "https://t/1", "ageRating": "12", "synopsisExcerpt": "E", "retired": 1 }] }""".stripMargin,
    // A film missing a required field: the macro fails the whole row, and so must the streamed read.
    s"""{ "_id": "Helios", "films": [{ "movie": { "title": "Lalka" }, "cast": [], "showtimes": [], "externalIds": {} }] }""",
    s"""{ "_id": "Helios", "films": [{ "movie": { "title": "Lalka" }, "cast": [], "director": [], "externalIds": {} }] }""")

  "the archive's registry" should "read and write showtimes and films with the hand-written codecs" in {
    thePoint {
      ScrapeArchiveCodecs.registry.get(classOf[Showtime]) shouldBe ShowtimeCodec
      ScrapeArchiveCodecs.registry.get(classOf[ArchivedFilmDto]).getClass.getName should include("StreamingArchivedFilmCodec")
    }
  }

  "an archived listing" should "read every stored shape exactly as the macro codecs read it" in {
    thePoint {
      rows.foreach { json =>
        val (viaMacro, streamed) = both(json)
        withClue(json) {
          streamed.isSuccess shouldBe viaMacro.isSuccess
          streamed.toOption shouldBe viaMacro.toOption
        }
      }
      both(rows.head)._2.get.films.get.head.showtimes should have size 3
    }
  }

  it should "be written exactly as the macro codecs write it" in {
    thePoint {
      rows.flatMap(both(_)._1.toOption).foreach { row =>
        def written(codec: Codec[StoredScrapeDto]) = {
          val out = new BsonDocument(); codec.encode(new BsonDocumentWriter(out), row, EncoderContext.builder().build()); out
        }
        written(ScrapeArchiveCodecs.registry.get(classOf[StoredScrapeDto])) shouldBe written(macroRegistry.get(classOf[StoredScrapeDto]))
      }
    }
  }

  // The venue's cut synopsis, kept for matching only: carried through the archive with the rest of the listing, and
  // absent — read back as no excerpt — on every film archived before the field existed.
  it should "carry a listing's synopsis excerpt through the archive, and read an older film's as none" in {
    val dateTime = java.time.LocalDateTime.of(2026, 12, 17, 13, 0)
    val listing  = models.CinemaMovie(models.Movie("Lalka"), models.KinoMOKMiedzyrzecz, None, None, None, Nil, Nil,
      Seq(Showtime(dateTime, None)), synopsisExcerpt = Some("Z Kamilą Urzędowską, gdzie pośród"))
    val scrape   = SuccessfulScrape(java.time.Instant.parse("2026-12-17T13:00:00Z"), listingComplete = true, Seq(listing))
    val codec    = ScrapeArchiveCodecs.registry.get(classOf[StoredScrapeDto])
    val out      = new BsonDocument()
    codec.encode(new BsonDocumentWriter(out), StoredScrapeDto.fromSuccess(listing.cinema, None, scrape), EncoderContext.builder().build())
    out.getArray("films").get(0).asDocument.getString("synopsisExcerpt").getValue shouldBe "Z Kamilą Urzędowską, gdzie pośród"
    val read = StoredScrapeDto.toDomain(codec.decode(new BsonDocumentReader(out), DecoderContext.builder().build()))
    read.flatMap(_.lastSuccess).map(_.films) shouldBe Some(Seq(listing))

    val older = s"""{ "_id": "${listing.cinema.displayName}", "scrapedAt": $at, "films": [${film()}] }"""
    thePoint {
      StoredScrapeDto.toDomain(both(older)._2.get).flatMap(_.lastSuccess).map(_.films.map(_.synopsisExcerpt)) shouldBe Some(Seq(None))
    }
  }

  it should "read a film's booking URLs split at the film's prefix, before or after its showtimes" in {
    thePoint {
      services.movies.SplitBookingUrlShapes.shouldReadWhole(ScrapeArchiveCodecs.registry.get(classOf[StoredScrapeDto]))(fields =>
        s"""{ "_id": "Helios", "films": [{ "movie": { "title": "Lalka" }, "cast": [], "director": [], $fields, "externalIds": {} }] }""")(
        _.films.get.head.showtimes)
    }
  }

  it should "write a film's booking URLs split at the prefix they share, and read them back unchanged" in {
    val dateTime = java.time.LocalDateTime.of(2026, 12, 17, 13, 0)
    val film = ArchivedFilmDto(models.Movie("Lalka"), None, None, None, Nil, Nil, Seq(
      Showtime(dateTime, Some("https://kino.example/buy?show=101")), Showtime(dateTime, Some("https://kino.example/buy?show=2"))),
      Map.empty, None, None)
    val codec = ScrapeArchiveCodecs.registry.get(classOf[ArchivedFilmDto])
    val out   = new BsonDocument()
    codec.encode(new BsonDocumentWriter(out), film, EncoderContext.builder().build())
    thePoint {
      out.toJson should include(""""bookingUrlPrefix": "https://kino.example/buy?show=", "showtimes": [""")
      out.toJson should not include(""""bookingUrl":""")
      codec.decode(new BsonDocumentReader(out), DecoderContext.builder().build()) shouldBe film
    }
  }

  // The gone-page back-off reads which source a 404 came from; a marker that lost it on the way through
  // storage would park nothing, and one written before the field reads back as an unknown source.
  "a barren marker" should "keep the source it was read from through storage" in {
    val marker = BarrenAttempt(java.time.Instant.parse("2026-10-11T00:00:00Z"), ScrapeOutcome.Failed, Some("HTTP 404"),
      sourceKey = Some("flicks.us/cinema/acme"))
    thePoint {
      BarrenAttemptDto.from(marker).toDomain shouldBe Some(marker)
      BarrenAttemptDto.from(marker.copy(sourceKey = None)).toDomain.flatMap(_.sourceKey) shouldBe None
    }
  }
}

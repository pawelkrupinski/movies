package services.movies

import models.{CardId, CityScreening, CitySlug, FilmId, Movie, ScreeningId, Showtime, ShowtimeCodec}
import org.bson.codecs.{Codec, DecoderContext, EncoderContext}
import org.bson.{BsonDocument, BsonDocumentReader, BsonDocumentWriter, BsonValue}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.readmodel.ReadModelCodecs
import services.scrapes.{ArchivedFilmDto, ScrapeArchiveCodecs}

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Paths}
import java.security.MessageDigest
import java.time.Instant
import scala.jdk.CollectionConverters.*

/**
 * The stored shapes of showtimes and of the three rows that carry them split at their shared booking-URL prefix (`screenings`,
 * `web_screenings`, an archived listing's film), pinned over REAL captured showtimes: the 30k of the 08-06-2026 corpus capture's
 * movie documents (`read-model-derivation-rows.jsonl`, every slot's `showtimes` as prod stored them). Each showtime reads and is
 * written back as it was stored; each slot's showtimes, written as each row, read back unchanged; and the bytes every row is
 * written as are pinned by one digest, taken before the codecs dropped their null encodings (2026-12-29), so a change to how
 * a showtime or a row holds its fields cannot move a stored byte unseen.
 */
class CapturedShowtimesWireSpec extends AnyFlatSpec with Matchers {

  private val documents: Vector[BsonDocument] =
    Files.readAllLines(Paths.get("test/resources/fixtures/08-06-2026/read-model-derivation-rows.jsonl"), UTF_8).asScala
      .iterator.filter(_.nonEmpty).map(BsonDocument.parse).toVector

  /** Every slot's stored showtimes, in the capture's order: (slot key, its showtime documents). */
  private val slots: Vector[(String, Vector[BsonDocument])] =
    documents.flatMap { movie =>
      val sourceData = movie.get("sourceData")
      if sourceData == null || !sourceData.isDocument then Vector.empty
      else sourceData.asDocument.entrySet.asScala.toVector.map { entry =>
        entry.getKey -> entry.getValue.asDocument.getArray("showtimes").getValues.asScala.toVector.map(_.asDocument)
      }
    }

  private val decoding = DecoderContext.builder().build()
  private val encoding = EncoderContext.builder().build()

  private def decoded(document: BsonDocument): Showtime = ShowtimeCodec.decode(new BsonDocumentReader(document), decoding)

  private def written[A](codec: Codec[A], value: A): BsonDocument = {
    val out = new BsonDocument()
    codec.encode(new BsonDocumentWriter(out), value, encoding)
    out
  }

  private def read[A](codec: Codec[A], document: BsonDocument): A = codec.decode(new BsonDocumentReader(document), decoding)

  private val screenings = MovieCodecs.registry.get(classOf[StoredScreeningsDto])
  private val cityScreenings = ReadModelCodecs.registry.get(classOf[CityScreening])
  private val archivedFilms = ScrapeArchiveCodecs.registry.get(classOf[ArchivedFilmDto])
  private val updatedAt = Instant.parse("2026-06-08T00:00:00Z")

  private def screeningsRow(slot: String, showtimes: Seq[Showtime]) =
    StoredScreeningsDto(s"f|$slot", FilmId("f"), slot, showtimes, updatedAt, Some("k"))
  private def cityScreening(slot: String, showtimes: Seq[Showtime]) =
    CityScreening(ScreeningId(s"f|$slot"), CardId("f"), CitySlug("poznan"), slot, Some("https://h/1"), showtimes, Seq("k"))
  private def archivedFilm(slot: String, showtimes: Seq[Showtime]) =
    ArchivedFilmDto(Movie(slot), None, Some("https://h/1"), None, Nil, Seq("D"), showtimes, Map("tmdb" -> "1"), None, None)

  "the capture" should "hold the corpus' showtimes" in {
    (slots.size, slots.map(_._2.size).sum) shouldBe ((5758, 30164))
  }

  "every captured showtime" should "be written back exactly as it was stored" in {
    slots.foreach { case (slot, stored) =>
      stored.foreach { document =>
        withClue(s"$slot: ${document.toJson}") { written(ShowtimeCodec, decoded(document)) shouldBe document }
      }
    }
  }

  "every captured slot's showtimes" should "read back unchanged from each row that stores them split at their prefix" in {
    slots.foreach { case (slot, stored) =>
      val showtimes = stored.map(decoded)
      withClue(slot) {
        read(screenings, written(screenings, screeningsRow(slot, showtimes))).showtimes shouldBe showtimes
        read(cityScreenings, written(cityScreenings, cityScreening(slot, showtimes))).showtimes shouldBe showtimes
        read(archivedFilms, written(archivedFilms, archivedFilm(slot, showtimes))).showtimes shouldBe showtimes
      }
    }
  }

  they should "be written as the same bytes they were before the codecs dropped their null encodings" in {
    val digest = MessageDigest.getInstance("SHA-256")
    def add(document: BsonValue): Unit = digest.update(document.asDocument.toJson.getBytes(UTF_8))
    slots.foreach { case (slot, stored) =>
      val showtimes = stored.map(decoded)
      showtimes.foreach(showtime => add(written(ShowtimeCodec, showtime)))
      add(written(screenings, screeningsRow(slot, showtimes)))
      add(written(cityScreenings, cityScreening(slot, showtimes)))
      add(written(archivedFilms, archivedFilm(slot, showtimes)))
    }
    digest.digest().map(byte => f"$byte%02x").mkString shouldBe "12a6062ce39057763c5afbe6fb0f7ce002071b99b874a7f939b2bf27a5382a70"
  }
}

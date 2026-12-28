package services.movies

import models.{FilmId, Showtime, ShowtimeCodec, ShowtimeJson}
import org.bson.codecs.{DecoderContext, EncoderContext}
import org.bson.{BsonArray, BsonDocument, BsonDocumentReader, BsonDocumentWriter}
import org.scalacheck.Gen
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import play.api.libs.json.*
import services.SeededProperties
import tools.BsonRoundTrip

import java.time.{Instant, LocalDateTime, ZoneOffset}
import scala.jdk.CollectionConverters.*

/** The stored and wire shapes of a showtime, stated as rules over drawn showtimes — wholly stored, split at the
 *  prefix their row shares, in either field order — where `ShowtimeDecodeSpec` and `ShowtimeJsonSpec` pin the
 *  captured shapes one by one. A malformed document is a failure value (JSON) or the codec's one named exception (BSON). */
class ShowtimeCodecPropertySpec extends AnyFlatSpec with Matchers with SeededProperties {

  private val codec    = MovieCodecs.registry.get(classOf[StoredScreeningsDto])
  private val decoding = DecoderContext.builder().build()

  private val genDateTime: Gen[LocalDateTime] =
    Gen.choose(946684800L, 4102444800L).map(LocalDateTime.ofEpochSecond(_, 0, ZoneOffset.UTC))

  private val genText: Gen[String] =
    Gen.choose(0, 8).flatMap(Gen.listOfN(_, Gen.oneOf("abcXYZ019-_/?=&.%", "é", " ", "ł", "日", "🎬"))).map(_.mkString)

  private val hosts = Seq("https://kino.example/buy?show=", "https://tickets.example/s/", "https://x/")

  private def genUrlAt(host: String): Gen[String] = genText.map(host + _)
  private val genUrl: Gen[String]                 = Gen.oneOf(hosts).flatMap(genUrlAt)
  private val genFormat: Gen[List[String]]        = Gen.choose(0, 3).flatMap(Gen.listOfN(_, Gen.oneOf("2D", "3D", "NAP", "IMAX", "ATMOS")))
  private val genRoom: Gen[Option[String]]        = Gen.option(genText)

  private def showtime(url: Gen[Option[String]]): Gen[Showtime] =
    for  at <- genDateTime; u <- url; room <- genRoom; format <- genFormat  yield Showtime(at, u, room, format)

  private val genShowtime: Gen[Showtime] = showtime(Gen.option(genUrl))

  /** A row's showtimes: all of one host (so the row splits them), some without a URL, or a mix of hosts (no shared prefix). */
  private val genShowtimes: Gen[Seq[Showtime]] = Gen.frequency(
    3 -> Gen.oneOf(hosts).flatMap(h => Gen.choose(0, 5).flatMap(Gen.listOfN(_, showtime(Gen.option(genUrlAt(h)))))),
    1 -> Gen.choose(0, 5).flatMap(Gen.listOfN(_, genShowtime)))

  private val genRow: Gen[StoredScreeningsDto] =
    for  showtimes <- genShowtimes; key <- Gen.option(genText) 
    yield StoredScreeningsDto("film|2026\u001fHelios", FilmId("film|2026"), "Helios", showtimes, Instant.parse("2026-09-30T10:00:00Z"), key)

  private def written(row: StoredScreeningsDto): BsonDocument = {
    val out = new BsonDocument()
    codec.encode(new BsonDocumentWriter(out), row, EncoderContext.builder().build())
    out
  }

  private def read(document: BsonDocument): StoredScreeningsDto = codec.decode(new BsonDocumentReader(document), decoding)

  private def showtimeDocuments(document: BsonDocument): Seq[BsonDocument] =
    document.getArray("showtimes").getValues.asScala.toSeq.map(_.asDocument)

  "a showtime" should "survive the codec and the BSON bytes, whole" in {
    forSeeded(genShowtime)(s => BsonRoundTrip.throughCodec(ShowtimeCodec)(s) shouldBe s)
  }

  "a screenings row" should "survive the codec and the BSON bytes, its showtimes split at the prefix they share or not" in {
    forSeeded(genRow)(row => BsonRoundTrip.throughCodec(codec)(row) shouldBe row)
  }

  it should "store a shared booking-URL prefix once and only the rest in each showtime" in {
    forSeeded(genRow) { row =>
      val document = written(row)
      val urls     = row.showtimes.flatMap(_.bookingUrl)
      if document.containsKey("bookingUrlPrefix") then {
        val prefix = document.getString("bookingUrlPrefix").getValue
        prefix should not be empty
        urls.size should be >= 2
        urls.foreach(_ should startWith(prefix))
        showtimeDocuments(document).foreach(s => s.containsKey("bookingUrl") shouldBe false)
        showtimeDocuments(document).count(_.containsKey("bookingUrlRest")) shouldBe urls.size
      } else {
        showtimeDocuments(document).foreach(s => s.containsKey("bookingUrlRest") shouldBe false)
        succeed
      }
    }
  }

  it should "split exactly the rows whose URLs share a host, and keep the URL whole where nothing is shared" in {
    forSeeded(Gen.oneOf(hosts).flatMap(h => Gen.choose(2, 5).flatMap(Gen.listOfN(_, showtime(genUrlAt(h).map(Option(_))))))) { showtimes =>
      val row = StoredScreeningsDto("a", FilmId("a"), "Helios", showtimes, Instant.EPOCH, None)
      written(row).containsKey("bookingUrlPrefix") shouldBe true
      val whole = row.copy(showtimes = showtimes.take(1))
      written(whole).containsKey("bookingUrlPrefix") shouldBe false
      showtimeDocuments(written(whole)).head.getString("bookingUrl").getValue shouldBe showtimes.head.bookingUrl.get
    }
  }

  it should "read the same whether the prefix is stored before its showtimes or after them" in {
    forSeeded(genRow) { row =>
      val document = written(row)
      val reversed = new BsonDocument()
      document.entrySet.asScala.filterNot(_.getKey == "bookingUrlPrefix").foreach(e => reversed.put(e.getKey, e.getValue))
      if document.containsKey("bookingUrlPrefix") then reversed.put("bookingUrlPrefix", document.get("bookingUrlPrefix"))
      read(reversed) shouldBe row
      read(document) shouldBe row
    }
  }

  it should "read through a field it does not know, as the macro codec did" in {
    forSeeded(genRow) { row =>
      val document = written(row)
      document.put("retired", new BsonArray(java.util.List.of(new BsonDocument("n", new org.bson.BsonInt32(1)))))
      showtimeDocuments(document).foreach(_.put("legacy", new org.bson.BsonString("x")))
      read(document) shouldBe row
    }
  }

  "a showtime held split" should "equal and hash as the showtime holding its whole URL" in {
    forSeeded(genShowtime) { s =>
      s.bookingUrl.foreach { url =>
        val prefix = hosts.find(url.startsWith).get
        val split  = s.withUrlPrefix(prefix)
        split shouldBe s
        split.hashCode shouldBe s.hashCode
        split.bookingUrl shouldBe s.bookingUrl
      }
    }
  }

  private given Format[LocalDateTime] = Format(Reads.DefaultLocalDateTimeReads, Writes.DefaultLocalDateTimeWrites)
  private val json                    = ShowtimeJson.format

  "a showtime as JSON" should "survive writing and reading" in {
    forSeeded(genShowtime)(s => json.reads(json.writes(s)) shouldBe JsSuccess(s))
  }

  it should "omit what is unset, and always carry the format" in {
    forSeeded(genShowtime) { s =>
      val written = json.writes(s)
      (written \ "bookingUrl").isDefined shouldBe s.bookingUrl.isDefined
      (written \ "room").isDefined shouldBe s.room.isDefined
      (written \ "format").as[List[String]] shouldBe s.format
    }
  }

  it should "read a document with no date-time, or a date-time that is no date, as an error value naming it" in {
    forSeeded(genShowtime) { s =>
      val good = json.writes(s)
      val without = good - "dateTime"
      val garbled = good + ("dateTime" -> JsString("not a date"))
      Seq(without, garbled).foreach { bad =>
        val result = json.reads(bad)
        result.isError shouldBe true
        result.asEither.left.toOption.get.map(_._1.toString) should contain("/dateTime")
      }
    }
  }
}

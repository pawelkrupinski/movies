package services.movies

import java.util.concurrent.atomic.AtomicLong

import com.mongodb.client.model.changestream.ChangeStreamDocument
import org.bson.codecs.{Decoder, DecoderContext}
import org.bson.{BsonDocument, BsonInt32, BsonReader, BsonString}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import tools.LogCapture

/** What a change stream's decoder says of a document it cannot decode, and how it names the `_id` the document key carries. */
class ChangeEventDecoderSpec extends AnyFlatSpec with Matchers {

  private val refusing = new Decoder[String] {
    def decode(reader: BsonReader, context: DecoderContext): String = throw new IllegalStateException("not a film")
  }

  private def event(fullDocument: BsonDocument, key: BsonDocument = null): ChangeStreamDocument[BsonDocument] =
    new ChangeStreamDocument[BsonDocument]("insert", new BsonDocument("_data", new BsonString("token")),
      null, null, null, fullDocument, null, key, null, null, null, null, null, null, null)

  private def skippedLines(decoder: ChangeEventDecoder[String], fullDocument: BsonDocument): Seq[String] =
    LogCapture.errorsThisThread("services.movies.ChangeEventDecoder")(decoder.postImage(event(fullDocument)) shouldBe ChangeEventDecoder.PostImage.Undecodable)

  "an undecodable document" should "be named by its _id (a string as it is, any other value as BSON prints it), or by `<none>` when it has none" in {
    val decoder = new ChangeEventDecoder[String]("movies", refusing, DecodeFailureMetrics.noop, new _root_.tools.Stopwatch(() => 0L))

    def idOf(document: BsonDocument): String = skippedLines(new ChangeEventDecoder[String]("movies", refusing, DecodeFailureMetrics.noop,
      new _root_.tools.Stopwatch(() => 0L)), document).head.dropWhile(_ != '=').drop(1).takeWhile(_ != ' ')

    idOf(new BsonDocument("_id", new BsonInt32(7))) shouldBe "BsonInt32{value=7}"
    idOf(new BsonDocument("_id", new BsonString("a|2020"))) shouldBe "a|2020"
    idOf(new BsonDocument()) shouldBe "<none>"
    decoder.postImage(event(null)) shouldBe ChangeEventDecoder.PostImage.Absent
  }

  "the skip line" should "say how many more were skipped since the last line, and only once a minute" in {
    val nanos   = new AtomicLong(0L)
    val decoder = new ChangeEventDecoder[String]("movies", refusing, DecodeFailureMetrics.noop, new _root_.tools.Stopwatch(() => nanos.get))
    val document = new BsonDocument("_id", new BsonString("bad"))

    skippedLines(decoder, document) should have size 1
    skippedLines(decoder, document) shouldBe empty
    nanos.set(ChangeEventDecoder.LogIntervalNanos)
    val later = skippedLines(decoder, document)

    later should have size 1
    later.head should endWith ("; 1 more skipped since the last line.")
  }

  "a delete's document key" should "name its _id: a string as it is, any other value as BSON prints it" in {
    ChangeEventDecoder.documentIdOf(event(null, new BsonDocument("_id", new BsonString("a|2020")))) shouldBe Some("a|2020")
    ChangeEventDecoder.documentIdOf(event(null, new BsonDocument("_id", new BsonInt32(7)))) shouldBe Some("BsonInt32{value=7}")
    ChangeEventDecoder.documentIdOf(event(null)) shouldBe None
  }
}

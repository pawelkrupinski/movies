package services.movies

import models.{SourceData, TitleSearch}
import org.bson.codecs.{DecoderContext, EncoderContext}
import org.bson.{BsonArray, BsonBoolean, BsonDocument, BsonDocumentReader, BsonDocumentWriter, BsonDouble, BsonInt32, BsonInt64, BsonNull, BsonString, BsonValue}
import org.scalacheck.Gen
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.SeededProperties
import services.ShowtimeGenerators.genShowtime
import tools.BsonRoundTrip

import scala.jdk.CollectionConverters.*

/** The stored shape of a venue or TMDB slot as rules over drawn slots: whatever the codec writes it reads back field by
 *  field (`SourceData.equals` is blind to showtimes and the order of the cast, so every field is compared itself), the
 *  cache-only fields never reach the document, and a document older or odder than the writer's reads the way its legacy
 *  rules say — a text only from a string, a number only from an int32, a list from an array or one comma-joined string,
 *  an unknown field skipped — whatever order its fields come in. `MovieCodecsSpec` keeps the captured shapes. */
class SourceDataCodecPropertySpec extends AnyFlatSpec with Matchers with SeededProperties {

  private val codec    = MovieCodecs.registry.get(classOf[SourceData])
  private val decoding = DecoderContext.builder().build()

  private val genText: Gen[String] =
    Gen.choose(0, 8).flatMap(Gen.listOfN(_, Gen.oneOf("a", "Z", "7", " ", "ł", "日", "🎬", "$", "."))).map(_.mkString)

  /** A name a comma-joined list can carry: no comma, and not only blanks. */
  private val genName: Gen[String] = for { head <- Gen.oneOf("A", "b", "Ł", "日"); rest <- genText.map(_.replace(",", "")) } yield head + rest

  private val genInt: Gen[Int]          = Gen.oneOf(Gen.choose(-1000, 3000), Gen.oneOf(0, Int.MinValue, Int.MaxValue))
  private val genNames: Gen[Seq[String]] = Gen.choose(0, 4).flatMap(Gen.listOfN(_, genText))
  private val genTitleSearch: Gen[TitleSearch] =
    for { key <- genText; rank <- Gen.option(Gen.choose(1, 20)); rivals <- Gen.choose(0, 9) } yield TitleSearch(key, rank, rivals)

  private val genSlot: Gen[SourceData] = for {
    titles        <- Gen.listOfN(5, Gen.option(genText))
    synopsis      <- Gen.option(genText)
    cast          <- genNames
    director      <- genNames
    countries     <- genNames
    genres        <- genNames
    runtime       <- Gen.option(genInt)
    year          <- Gen.option(genInt)
    urls          <- Gen.listOfN(3, Gen.option(genText))
    language      <- Gen.option(genText)
    ageRating     <- Gen.option(genText)
    showtimes     <- Gen.choose(0, 4).flatMap(Gen.listOfN(_, genShowtime))
    searches      <- Gen.choose(0, 3).flatMap(Gen.listOfN(_, genTitleSearch))
    digest        <- Gen.option(genInt)
    startMinutes  <- Gen.option(Gen.choose(0, 3).flatMap(Gen.listOfN(_, genInt)).map(l => IArray.from(l)))
  } yield SourceData(
    title = titles.head, rawTitle = titles(1), originalTitle = titles(2), englishTitle = titles(3), synopsis = synopsis,
    cast = cast, director = director, runtimeMinutes = runtime, releaseYear = year, countries = countries, genres = genres,
    posterUrl = urls.head, filmUrl = urls(1), trailerUrl = urls(2), showtimes = showtimes, language = language,
    showtimesDigest = digest, showtimeStartMinutes = startMinutes, ageRating = ageRating, titleSearches = searches)

  private def written(slot: SourceData): BsonDocument = {
    val out = new BsonDocument()
    codec.encode(new BsonDocumentWriter(out), slot, EncoderContext.builder().build())
    out
  }

  private def read(document: BsonDocument): SourceData = codec.decode(new BsonDocumentReader(BsonRoundTrip(document)), decoding)

  /** Every field a slot persists, as a value that compares by content (showtimes and cast order included). */
  private def fields(s: SourceData): Product = (
    s.title, s.rawTitle, s.originalTitle, s.englishTitle, s.synopsis, s.cast.toList, s.director.toList, s.runtimeMinutes,
    s.releaseYear, s.countries.toList, s.genres.toList, s.posterUrl, s.filmUrl, s.trailerUrl, s.language, s.ageRating,
    s.showtimes.toList, s.titleSearches.toList, s.showtimesDigest, s.showtimeStartMinutes.map(_.toList))

  private val textFields = Seq("title", "rawTitle", "originalTitle", "englishTitle", "synopsis", "posterUrl", "filmUrl", "trailerUrl", "language", "ageRating")
  private val listFields = Seq("cast", "director", "countries", "genres")
  private val intFields  = Seq("runtimeMinutes", "releaseYear")

  private def textOf(slot: SourceData, field: String): Option[String] = field match {
    case "title" => slot.title; case "rawTitle" => slot.rawTitle; case "originalTitle" => slot.originalTitle
    case "englishTitle" => slot.englishTitle; case "synopsis" => slot.synopsis; case "posterUrl" => slot.posterUrl
    case "filmUrl" => slot.filmUrl; case "trailerUrl" => slot.trailerUrl; case "language" => slot.language
    case _ => slot.ageRating
  }
  private def listOf(slot: SourceData, field: String): Seq[String] = field match {
    case "cast" => slot.cast; case "director" => slot.director; case "countries" => slot.countries; case _ => slot.genres
  }
  private def intOf(slot: SourceData, field: String): Option[Int] = if (field == "runtimeMinutes") slot.runtimeMinutes else slot.releaseYear

  private val genNotAString: Gen[BsonValue] = Gen.oneOf(
    genInt.map(new BsonInt32(_)), Gen.choose(-1e6, 1e6).map(new BsonDouble(_)), Gen.oneOf(true, false).map(new BsonBoolean(_)),
    Gen.const[BsonValue](BsonNull.VALUE), Gen.const[BsonValue](new BsonArray()), Gen.const[BsonValue](new BsonDocument("x", new BsonInt32(1))))

  private val genNotAnInt32: Gen[BsonValue] = Gen.oneOf(
    genInt.map(i => new BsonInt64(i.toLong)), genText.map(new BsonString(_)), Gen.choose(-1e6, 1e6).map(new BsonDouble(_)),
    Gen.const[BsonValue](BsonNull.VALUE), Gen.const[BsonValue](new BsonArray()), Gen.const[BsonValue](new BsonDocument("x", new BsonInt32(1))))

  private val genNotAList: Gen[BsonValue] = Gen.oneOf(
    genInt.map(new BsonInt32(_)), Gen.const[BsonValue](BsonNull.VALUE), Gen.const[BsonValue](new BsonDocument("x", new BsonInt32(1))),
    Gen.oneOf(true, false).map(new BsonBoolean(_)))

  "a slot" should "read back as written, every persisted field itself" in {
    forSeeded(genSlot) { slot =>
      val back = read(written(slot))
      fields(back) shouldBe fields(slot.persisted)
    }
  }

  it should "never write a cache-only field, whatever the slot carries" in {
    forSeeded(genSlot) { slot =>
      val document = written(slot)
      document.containsKey("showtimesDigest") shouldBe false
      document.containsKey("showtimeStartMinutes") shouldBe false
    }
  }

  it should "read a document with no field as the empty slot, and any one field alone as just that field" in {
    read(new BsonDocument()) shouldBe SourceData()
    fields(read(new BsonDocument())) shouldBe fields(SourceData())
    forSeeded(Gen.zip(Gen.oneOf(textFields), genText)) { (field, text) =>
      val back = read(new BsonDocument(field, new BsonString(text)))
      textFields.foreach(f => textOf(back, f) shouldBe (if (f == field) Some(text) else None))
      fields(back.copy(title = None, rawTitle = None, originalTitle = None, englishTitle = None, synopsis = None, posterUrl = None,
        filmUrl = None, trailerUrl = None, language = None, ageRating = None)) shouldBe fields(SourceData())
    }
  }

  it should "read a text field only from a string, and any other type as absent" in {
    forSeeded(Gen.zip(Gen.oneOf(textFields), genNotAString, genText)) { (field, wrong, text) =>
      val back = read(new BsonDocument(field, wrong).append("synopsis", new BsonString(text)))
      textOf(back, field) shouldBe (if (field == "synopsis") Some(text) else None)
      back.synopsis shouldBe Some(text)
    }
  }

  it should "read a number only from an int32, and any other type as absent" in {
    forSeeded(Gen.zip(Gen.oneOf(intFields), genNotAnInt32, genInt)) { (field, wrong, n) =>
      val back = read(new BsonDocument(field, wrong).append("title", new BsonString("t")))
      intOf(back, field) shouldBe None
      intOf(read(new BsonDocument(field, new BsonInt32(n))), field) shouldBe Some(n)
      back.title shouldBe Some("t")
    }
  }

  it should "read a list from an array in its order, and a non-list as empty" in {
    forSeeded(Gen.zip(Gen.oneOf(listFields), genNames, genNotAList)) { (field, names, wrong) =>
      val array = new BsonArray(names.map(n => new BsonString(n): BsonValue).asJava)
      listOf(read(new BsonDocument(field, array)), field).toList shouldBe names.toList
      listOf(read(new BsonDocument(field, wrong)), field) shouldBe empty
    }
  }

  it should "read a list from one comma-joined string, each name trimmed and the blank ones gone" in {
    forSeeded(Gen.zip(Gen.oneOf(listFields), Gen.choose(0, 5).flatMap(Gen.listOfN(_, Gen.zip(genName, Gen.oneOf("", " ", "  "), Gen.oneOf("", " ")))),
      Gen.choose(0, 2))) { (field, names, blanks) =>
      val joined = names.map { case (n, before, after) => before + n + after }.mkString("," * (blanks + 1))
      listOf(read(new BsonDocument(field, new BsonString(joined))), field).toList shouldBe names.map(_._1.trim).filter(_.nonEmpty)
    }
    listOf(read(new BsonDocument("cast", new BsonString(""))), "cast") shouldBe empty
    listOf(read(new BsonDocument("cast", new BsonString(" , ,"))), "cast") shouldBe empty
  }

  it should "skip a field it does not know, whatever it holds and wherever it sits among the known ones" in {
    val genUnknown: Gen[BsonValue] = Gen.oneOf(genNotAString, genText.map(new BsonString(_)), Gen.const[BsonValue](new BsonArray(java.util.List.of[BsonValue](new BsonDocument("deep", new BsonInt32(1))))))
    forSeeded(Gen.zip(genSlot, Gen.choose(0, 3).flatMap(Gen.listOfN(_, Gen.zip(Gen.oneOf("retired", "x", "detailPending", "Title"), genUnknown))), Gen.choose(0, 40))) {
      (slot, unknown, cut) =>
        val base      = written(slot)
        val entries   = base.entrySet().asScala.toList.map(e => e.getKey -> e.getValue)
        val at        = cut % (entries.size + 1)
        val (a, b)    = entries.splitAt(at)
        val mixed     = new BsonDocument()
        (a ++ unknown ++ b).foreach { case (k, v) => mixed.put(k, v) }
        fields(read(mixed)) shouldBe fields(slot.persisted)
    }
  }

  it should "read the same whichever order its fields come in" in {
    forSeeded(Gen.zip(genSlot, Gen.choose(0, 1000))) { (slot, salt) =>
      val entries  = written(slot).entrySet().asScala.toList.map(e => e.getKey -> e.getValue)
      val shuffled = new scala.util.Random(salt.toLong).shuffle(entries)
      val document = new BsonDocument()
      shuffled.foreach { case (k, v) => document.put(k, v) }
      fields(read(document)) shouldBe fields(slot.persisted)
    }
  }
}

package services.identity

import models.TmdbId
import org.bson.{BsonDocument, BsonInt32}
import org.scalacheck.Gen
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.SeededProperties
import services.identity.measures.Film
import services.identity.vocabulary.FilmCast

/** A film's record in the one stored format, as rules over drawn films: every fact reads back as written — from the
 *  document and from the bytes the driver writes —, an absent fact stays absent (directors unknown is not none), the hit
 *  a record gives is what the record says of itself, and the record's own document reads as the film it was. Texts vary
 *  over accents, CJK, emoji and a no-break space; every optional fact is drawn present and absent; the cast over none
 *  to four names of pairs. */
class IdentityAnswerBsonPropertySpec extends AnyFlatSpec with Matchers with SeededProperties {

  private val genText: Gen[String] =
    Gen.choose(0, 8).flatMap(Gen.listOfN(_, Gen.oneOf("a", "Z", "0", " ", "\u00a0", "\"", "é", "ł", "日", "🎬"))).map(_.mkString)
  private val genTexts: Gen[Seq[String]]  = Gen.choose(0, 3).flatMap(Gen.listOfN(_, genText))
  private val genCode: Gen[String]        = Gen.oneOf("PL", "DE", "GB", "US", "FR", "ZZ", "XX")
  private val genDay: Gen[java.time.LocalDate] = Gen.choose(-20000L, 25000L).map(java.time.LocalDate.ofEpochDay)

  private val genCast: Gen[FilmCast] =
    Gen.choose(1, 4).flatMap(n => Gen.listOfN(n, Gen.choose(1, 3).flatMap(k => Gen.listOfN(k, Gen.choose(Int.MinValue, Int.MaxValue)))))
      .map(pairs => FilmCast.ofPairs(pairs).get)

  private val genFilm: Gen[Film] = for {
    title <- genText; original <- Gen.option(genText); alternatives <- genTexts
    year <- Gen.option(Gen.oneOf(Gen.choose(1880, 2100), Gen.choose(-5, 5000)))
    runtime <- Gen.option(Gen.oneOf(Gen.const(0), Gen.choose(0, 600))); directors <- Gen.option(genTexts)
    countries <- Gen.option(Gen.choose(0, 3).flatMap(Gen.listOfN(_, genCode)))
    popularity <- Gen.option(Gen.choose(0.0, 5000.0)); imdb <- Gen.oneOf(Gen.const(0), Gen.choose(1, 99999999))
    released <- Gen.option(genDay); releaseCountries <- Gen.option(genText); releases <- Gen.option(genText)
    runtimes <- Gen.choose(0, 3).flatMap(Gen.listOfN(_, Gen.choose(1, 400))); tagline <- Gen.oneOf(Gen.const(0), Gen.choose(Int.MinValue, Int.MaxValue))
    certificates <- Gen.option(genText); language <- Gen.option(Gen.oneOf("en", "pl", "de", "xx", "zzz", "")); genres <- Gen.choose(0, (1 << 19) - 1)
    cast <- Gen.option(genCast)
  } yield Film(title, original, alternatives, year, runtime, directors, countries, popularity, imdb, released, releaseCountries, runtimes,
    releases, tagline, certificates, language, genres, cast)

  private def viaDriverBytes(d: BsonDocument): BsonDocument = new org.bson.RawBsonDocument(d, new org.bson.codecs.BsonDocumentCodec()).toBsonDocument

  "a film's record" should "read back with every fact, from the document and from the bytes the driver writes" in {
    forSeeded(genFilm) { film =>
      val written = IdentityAnswerBson.film(Some(film))
      IdentityAnswerBson.filmOf(written) shouldBe Some(film)
      IdentityAnswerBson.filmOf(viaDriverBytes(written.asDocument)) shouldBe Some(film)
      IdentityAnswerBson.recordOf(IdentityAnswerBson.record(film)) shouldBe film
    }
  }

  it should "write no field for a fact that is absent or at its default, so that unknown stays distinct from none" in {
    forSeeded(genFilm) { film =>
      val d = IdentityAnswerBson.record(film)
      d.containsKey("directors") shouldBe film.directors.isDefined
      d.containsKey("countries") shouldBe film.countries.isDefined
      d.containsKey("year") shouldBe film.year.isDefined
      d.containsKey("imdbNumber") shouldBe film.imdbNumber > 0
      d.containsKey("taglineKey") shouldBe film.taglineKey != 0
      d.containsKey("genreBits") shouldBe film.genreBits != 0
      d.containsKey("alternativeRuntimes") shouldBe film.alternativeRuntimes.nonEmpty
      d.containsKey("castPairs") shouldBe film.cast.isDefined
      d.getArray("alternativeTitles").size shouldBe film.alternativeTitles.size
    }
  }

  it should "give a hit that restates the record's title, original title, year and popularity, a stated fallback for none" in {
    forSeeded(Gen.zip(genFilm, Gen.choose(-1.0, 1.0), Gen.choose(1, 1000000))) { case (film, fallback, id) =>
      val hit = IdentityAnswerBson.hitOf(TmdbId(id), IdentityAnswerBson.record(film), fallback)
      hit.tmdbId shouldBe TmdbId(id)
      hit.title shouldBe film.title
      hit.originalTitle shouldBe film.originalTitle
      hit.year shouldBe film.year
      hit.popularity shouldBe film.popularity.getOrElse(fallback)
    }
  }

  it should "read a popularity stored as an integer or a double as the same double" in {
    forSeeded(Gen.choose(-1000, 1000)) { n =>
      val d = new BsonDocument("title", new org.bson.BsonString("t")).append("popularity", new BsonInt32(n))
      IdentityAnswerBson.recordOf(d).popularity shouldBe Some(n.toDouble)
    }
  }

  it should "read a null film as no film" in {
    IdentityAnswerBson.filmOf(IdentityAnswerBson.film(None)) shouldBe None
  }
}

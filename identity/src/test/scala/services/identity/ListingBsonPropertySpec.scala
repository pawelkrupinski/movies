package services.identity

import java.time.LocalDate

import models.{Cinema, ListingKey}
import org.scalacheck.Gen
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.SeededProperties
import services.identity.measures.Listing
import services.identity.vocabulary.{CatalogueId, ListedCast, ProseWords, ScreeningDays, VenueNames}

/** A listing in its stored document, as rules over drawn listings: every field the model and the stages after it read
 *  comes back as written, those OUTSIDE the listing's equality too (poster, days, names, words), from the document and
 *  from the bytes the driver writes. Venues vary over the whole roster that can be placed, keys over both shapes, days
 *  over none, many (a window of the calendar) and a lean read's season alone (before and after the season opens in
 *  July), hashes over the Int range, standing over billed and kept; texts over accents, CJK, emoji and a no-break space. */
class ListingBsonPropertySpec extends AnyFlatSpec with Matchers with SeededProperties {

  private val placeable: Seq[Cinema] = Cinema.all.filter(c => ListingBson.placeable(new org.bson.BsonDocument("cinema", new org.bson.BsonString(c.displayName))))

  private val genText: Gen[String] =
    Gen.choose(0, 8).flatMap(Gen.listOfN(_, Gen.oneOf("a", "Z", "0", " ", "\u00a0", "\"", "é", "ł", "日", "🎬"))).map(_.mkString)
  private val genTexts: Gen[Seq[String]] = Gen.choose(0, 3).flatMap(Gen.listOfN(_, genText))
  private val genHashes: Gen[Seq[Int]]   = Gen.choose(0, 4).flatMap(Gen.listOfN(_, Gen.choose(Int.MinValue, Int.MaxValue)))
  private val genDay: Gen[LocalDate]     = Gen.choose(LocalDate.of(2020, 1, 1).toEpochDay, LocalDate.of(2032, 12, 31).toEpochDay).map(LocalDate.ofEpochDay)

  private val genKey: Gen[ListingKey] = Gen.oneOf(
    for { p <- genText; r <- genText; v <- genText } yield ListingKey.Native(v, p, r),
    for { r <- genText; v <- genText; y <- Gen.option(Gen.choose(1900, 2100)); ds <- genTexts } yield ListingKey.Published(v, r, y, ds))

  private val genScreenings: Gen[ScreeningDays] = Gen.oneOf(
    Gen.const(ScreeningDays.None),
    Gen.choose(1, 5).flatMap(Gen.listOfN(_, genDay)).map(ScreeningDays.of),
    genDay.map(ScreeningDays.ofSeason))

  private val genListing: Gen[Listing] = for {
    cinema <- Gen.oneOf(placeable); key <- genKey; raw <- genText; title <- genText; clean <- genText
    year <- Gen.option(Gen.choose(1880, 2100)); directors <- genTexts; runtime <- Gen.option(Gen.choose(0, 600))
    page <- Gen.option(genText); original <- Gen.option(genText); countries <- genTexts
    catalogue <- Gen.choose(0, 2).flatMap(Gen.listOfN(_, Gen.zip(genText, genText).map((s, i) => CatalogueId(s, i))))
    search <- Gen.option(genText); poster <- Gen.option(genText); screenings <- genScreenings
    names <- genHashes.map(VenueNames.ofHashes); proper <- Gen.option(genText); certificate <- Gen.option(genText)
    cast <- genHashes.map(ListedCast.ofHashes); upper <- Gen.option(Gen.choose(1900, 2100)); performance <- Gen.option(Gen.choose(1900, 2100))
    words <- genHashes.map(ProseWords.ofHashes); kept <- Gen.oneOf(Listing.Standing.Billed, Listing.Standing.Kept)
  } yield Listing(cinema, key, raw, title, clean, year, directors, runtime, page, original, countries, catalogue, search, poster, screenings,
    names, properTitle = proper, certificate = certificate, listedCast = cast, yearUpperBound = upper, performanceYear = performance,
    words = words, standing = kept)

  private def viaDriverBytes(d: org.bson.BsonDocument): org.bson.BsonDocument =
    new org.bson.RawBsonDocument(d, new org.bson.codecs.BsonDocumentCodec()).toBsonDocument

  "a listing" should "read back with every field, those outside its equality too, from the document and from the bytes" in {
    forSeeded(genListing) { l =>
      val doc = ListingBson.doc(l)
      Seq(ListingBson.of(doc), ListingBson.of(viaDriverBytes(doc))).foreach { back =>
        back shouldBe l
        back.poster shouldBe l.poster
        back.screenings shouldBe l.screenings
        back.screenings.firstYear shouldBe l.screenings.firstYear
        back.screenings.days shouldBe l.screenings.days
        back.names shouldBe l.names
        back.words shouldBe l.words
        back.standing shouldBe l.standing
        back.catalogueIds shouldBe l.catalogueIds
        back.cleanTitle shouldBe l.cleanTitle
      }
    }
  }

  it should "be placeable exactly when its venue is on the roster" in {
    forSeeded(Gen.zip(genListing, genText)) { case (l, other) =>
      ListingBson.placeable(ListingBson.doc(l)) shouldBe true
      val unknown = ListingBson.doc(l).append("cinema", new org.bson.BsonString(s"No such venue $other"))
      ListingBson.placeable(unknown) shouldBe false
    }
  }

  it should "write a kept listing's mark and a lean read's season only where they hold" in {
    forSeeded(genListing) { l =>
      val d = ListingBson.doc(l)
      d.containsKey("kept") shouldBe l.isKept
      d.containsKey("screenings") shouldBe !l.screenings.isEmpty
      d.containsKey("season") shouldBe (l.screenings.isEmpty && l.screenings.season.isDefined)
    }
  }

  "a lean read's season" should "come back as a day of the same season and the same first year" in {
    forSeeded(Gen.choose(1990, 2100).flatMap(s => Gen.option(Gen.oneOf(s, s + 1)).map(s -> _))) { case (season, firstYear) =>
      val day = ListingBson.seasonDay(season, firstYear)
      ScreeningDays.ofSeason(day).season shouldBe Some(season)
      day.getYear shouldBe firstYear.filter(_ > season).getOrElse(season)
    }
  }
}

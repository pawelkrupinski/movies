package services.identity

import models.TmdbId
import org.scalacheck.Gen
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.SeededProperties
import services.identity.CodecGenerators.{genFilm, genKey, genText}
import services.identity.vocabulary.{Pin, PinClaim}

import java.time.Instant

/** A pin in the `identity_pins` document, as rules over drawn pins: every claim, listing key, text and instant (to the
 *  nanosecond, over a century either side of the epoch) reads back as written, under the id it was stored under, and
 *  a claim kind that names a film is read as that very film. */
class MongoPinStorePropertySpec extends AnyFlatSpec with Matchers with SeededProperties {

  private val genClaim: Gen[PinClaim]    = Gen.oneOf(genFilm.map(PinClaim.IsFilm(_)), Gen.const(PinClaim.SameFilm), genFilm.map(PinClaim.NeverFilm(_)))
  private val genInstant: Gen[Instant]   = Gen.zip(Gen.choose(-3_200_000_000L, 3_200_000_000L), Gen.oneOf(Gen.const(0), Gen.choose(0, 999_999_999))).map { case (s, n) => Instant.ofEpochSecond(s, n.toLong) }
  private val genPin: Gen[Pin] = for {
    listings <- Gen.choose(1, 4).flatMap(Gen.listOfN(_, genKey)); claim <- genClaim
    author <- genText; reason <- genText; at <- genInstant
  } yield Pin(listings, claim, author, reason, at)

  "a pin" should "read back as written, under the id it was stored under" in {
    forSeeded(genPin) { pin =>
      val doc = MongoPinStore.encode(pin)
      MongoPinStore.decode(doc) shouldBe Right(pin)
      MongoPinStore.decode(doc).toOption.map(_.id) shouldBe doc.get("_id").map(_.asString.getValue)
    }
  }

  it should "store a film only for the claims that name one, and its kind as the claim says" in {
    forSeeded(genPin) { pin =>
      val doc = MongoPinStore.encode(pin)
      val (kind, film) = pin.claim match {
        case PinClaim.IsFilm(id)    => ("is-film", Some(id))
        case PinClaim.SameFilm      => ("same-film", None)
        case PinClaim.NeverFilm(id) => ("never-film", Some(id))
      }
      doc.get("kind").map(_.asString.getValue) shouldBe Some(kind)
      doc.get("tmdbId").filter(_.isInt32).map(id => TmdbId(id.asInt32.getValue)) shouldBe film
    }
  }
}

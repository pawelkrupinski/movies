package tools

import org.bson.{BsonDocument, BsonString}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import services.agreementasks.{HashedPoster, PosterAnswerStore}
import services.identity.vocabulary.{Answer, Pin, PinClaim, PosterHash, PosterQuestion}
import services.tmdb.{FamilyAnswerStore, InMemoryTmdbDocuments, TmdbKind}
import models.{ListingKey, TmdbId}

import java.time.Instant

/** A recording keeps prod's pins and filed family answers as prod held them, and the live drift check reads them back
 *  whole: one recorded before them holds none, and says so, rather than reading as "no pins, no answers". */
class ProdIdentityInputsSpec extends AnyFlatSpec with Matchers with ScratchDirectories {
  private val pin = Pin(Seq(ListingKey.Published("Kino Muza", "Lalka", None, Nil), ListingKey.Published("Kino Pod Baranami", "Lalka (2026)", None, Nil)),
    PinClaim.IsFilm(TmdbId(1081010)), "pawel", "the 2026 adaptation", Instant.parse("2026-10-20T10:00:00Z"))
  private val never = Pin(Seq(ListingKey.Published("Helios", "Rose", None, Nil)), PinClaim.NeverFilm(TmdbId(1176962)), "pawel", "not the 2025 Rose",
    Instant.parse("2026-10-21T10:00:00Z"))
  private val families = Map("imdb|title|Lalka" -> new BsonDocument("films", new BsonString("tt3")), "wiki|title|Rose" -> new BsonDocument())

  "a recording's prod inputs" should "read back as written" in {
    val root = tempDirectory("recording")
    ProdIdentityInputs.write(root, "pl", ProdIdentityInputs.Captured(Seq(pin, never), families)) shouldBe
      Seq(ProdIdentityInputs.pinsPath(root, "pl"), ProdIdentityInputs.familiesPath(root, "pl"))
    ProdIdentityInputs.readFrom(root, "pl") shouldBe Some(ProdIdentityInputs.Captured(Seq(pin, never), families))
  }

  they should "be none for a recording made before them, or for another country" in {
    val root = tempDirectory("recording")
    ProdIdentityInputs.readFrom(root, "pl") shouldBe None
    ProdIdentityInputs.write(root, "pl", ProdIdentityInputs.Captured(Nil, Map.empty))
    ProdIdentityInputs.readFrom(root, "de") shouldBe None
    ProdIdentityInputs.readFrom(root, "pl") shouldBe Some(ProdIdentityInputs.Captured(Nil, Map.empty))
  }

  // Identity live drift #88: the UK's film 1182440 has a flat poster, whose hash is 0, and the recording's JSON read it back an Int32
  "a poster's hash" should "be read off a recording as it was filed, however small" in {
    val (root, film, hashes) = (tempDirectory("recording"), TmdbId(1182440), Seq(PosterHash(2797662422043282988L), PosterHash(0L), PosterHash(-1L)))
    def store(docs: InMemoryTmdbDocuments) = new PosterAnswerStore(new FamilyAnswerStore(docs, SpecClock.Pinned, feed = new services.tmdb.FiledAnswerFeed), SpecClock.Pinned)
    val (prod, read) = (new InMemoryTmdbDocuments, new InMemoryTmdbDocuments)
    store(prod).file(PosterQuestion.Film(film), hashes.map(HashedPoster("/poster.jpg", _)))
    ProdIdentityInputs.write(root, "uk", ProdIdentityInputs.Captured(Nil, prod.get(TmdbKind.Family, Seq("poster|film|1182440"))))
    read.put(TmdbKind.Family, ProdIdentityInputs.readFrom(root, "uk").toSeq.flatMap(_.families))
    store(read).film(film) shouldBe Answer.Known(hashes)
  }
}

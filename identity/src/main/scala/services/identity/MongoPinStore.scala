package services.identity

import models.TmdbId
import java.time.Instant

import scala.util.Try

import org.mongodb.scala.bson.collection.immutable.Document
import org.mongodb.scala.bson.{BsonInt32, BsonNull, BsonValue}
import org.mongodb.scala.MongoDatabase
import play.api.Logging
import services.identity.vocabulary.{ListingKeyBson, Pin, PinClaim, PinStore}

/**
 * The pins in a keyed store ([[tools.KeyedStore]]): one document per pin, `_id` = the pin's content id. Tiny (an
 * escape hatch, not a workflow), so every read is a whole-collection scan. `documents` None -> disabled: reads are
 * empty and writes are refused, as for the other admin stores without Mongo.
 */
abstract class KeyedPinStore(documents: Option[tools.StoreDocuments]) extends PinStore {
  private val pins = new tools.KeyedStore(documents.getOrElse(tools.StoreDocuments.Absent), tools.KeyCodec.Text, KeyedPinStore.Codec)

  def all(): Seq[Pin] = pins.all().map(_._2)

  def insert(pin: Pin): Unit = {
    if documents.isEmpty then throw new IllegalStateException("identity_pins: no database")
    pins.put(pin.id, pin)
  }

  def delete(id: String): Boolean = pins.delete(id)
}

object KeyedPinStore extends Logging {
  /** A pin's fields beside its `_id`; a document that is no pin is logged and ignored. */
  val Codec: tools.DocCodec[Pin] = new tools.DocCodec[Pin] {
    def encode(pin: Pin): Document = MongoPinStore.encode(pin)
    def decode(document: Document): Option[Pin] = MongoPinStore.decode(document) match {
      case Right(pin) => Some(pin)
      case Left(failure) =>
        logger.error(s"identity_pins: undecodable pin ${document.get("_id")}; ignored", failure)
        None
    }
  }
}

/** The `identity_pins` collection of the shared database, when there is one. */
final class MongoPinStore(sharedDb: Option[MongoDatabase]) extends KeyedPinStore(
  sharedDb.map(db => tools.MongoStoreDocuments.of(db.getCollection(MongoPinStore.Collection))))

object MongoPinStore {
  val Collection = "identity_pins"

  def encode(pin: Pin): Document = {
    val (kind, tmdbId) = pin.claim match {
      case PinClaim.IsFilm(id)    => ("is-film", Some(id))
      case PinClaim.SameFilm      => ("same-film", None)
      case PinClaim.NeverFilm(id) => ("never-film", Some(id))
    }
    Document(
      "_id"       -> pin.id,
      "kind"      -> kind,
      "tmdbId"    -> tmdbId.fold[BsonValue](BsonNull())(id => BsonInt32(id.value)),
      "listings"  -> ListingKeyBson.encodeAll(pin.listings),
      "author"    -> pin.author,
      "reason"    -> pin.reason,
      "createdAt" -> pin.createdAt.toString)
  }

  /** A stored pin, or why it does not decode (a field missing, a kind this code does not know). */
  def decode(d: Document): Either[Throwable, Pin] = Try {
    val doc    = d.toBsonDocument
    val tmdbId = Option(doc.get("tmdbId")).filter(_.isInt32).map(id => TmdbId(id.asInt32.getValue))
    val claim  = doc.getString("kind").getValue match {
      case "is-film"    => PinClaim.IsFilm(tmdbId.getOrElse(throw new NoSuchElementException("an is-film pin names no tmdbId")))
      case "same-film"  => PinClaim.SameFilm
      case "never-film" => PinClaim.NeverFilm(tmdbId.getOrElse(throw new NoSuchElementException("a never-film pin names no tmdbId")))
    }
    Pin(ListingKeyBson.decodeAll(doc.getArray("listings")), claim,
      doc.getString("author").getValue, doc.getString("reason").getValue, Instant.parse(doc.getString("createdAt").getValue))
  }.toEither
}

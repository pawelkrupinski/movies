package services.identity.vocabulary

import scala.concurrent.Await
import scala.concurrent.duration.FiniteDuration

import org.mongodb.scala.bson.collection.immutable.Document
import org.mongodb.scala.bson.{BsonDocument, BsonInt64}
import org.mongodb.scala.model.{Filters, Projections, WriteModel}
import org.mongodb.scala.{MongoCollection, ObservableFuture, SingleObservableFuture}

/** A stored document's content digest, which a rewrite of an unchanged document is skipped by: the model's families
 *  (`MongoIdentityModelStore`) and the traces (`MongoIdentityTraceStore`) both keep one. In a file of its own so the
 *  model store, which the rules version digests, does not reach the trace store, which changes no decision. */
private[identity] object DocumentDigest {
  /** `doc` with its content digest under `field`: 64 bits from its canonical JSON ([[tools.Digest.murmur64]]). */
  def of(doc: BsonDocument, field: String): BsonDocument = doc.clone().append(field, BsonInt64(tools.Digest.murmur64(doc.toJson)))

  /** Writes those of `docs` (id → document, digested under `field`) whose digest `collection` does not hold already,
   *  each as `write` models it; how many it wrote. Unguarded by design: each store has one writer per country (the
   *  model's update), the read only decides which documents moved, and a document another process wrote meanwhile is
   *  rewritten whole by the next update. */
  def writeMoved(collection: MongoCollection[Document], docs: Seq[(String, BsonDocument)], field: String, timeout: FiniteDuration)
                (write: (String, BsonDocument) => WriteModel[? <: Document]): Int = {
    val stored = Await.result(collection.find(Filters.in("_id", docs.map(_._1)*)).projection(Projections.include(field))
      .batchSize(tools.MongoReplies.Default).toFuture(), timeout)
      .flatMap(d => d.get("_id").map(_.asString.getValue -> d.get(field).flatMap(BsonFields.int64))).toMap
    val moved  = DocumentDigest.moved(docs, stored, field)
    if moved.nonEmpty then { Await.result(collection.bulkWrite(moved.map(write.tupled)).toFuture(), timeout): Unit }
    moved.size
  }

  /** Those of `docs` (id → document, digested under `field`) whose digest is not the one `stored` (id → its stored
   *  digest, none for a document stored without one) holds: a document stored with no digest, or not at all, moved. */
  def moved(docs: Seq[(String, BsonDocument)], stored: Map[String, Option[Long]], field: String): Seq[(String, BsonDocument)] =
    docs.filterNot { case (id, doc) => stored.get(id).flatten.contains(doc.getInt64(field).getValue) }
}
